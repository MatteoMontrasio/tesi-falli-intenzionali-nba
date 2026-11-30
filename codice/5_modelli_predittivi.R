# =====================================================================
# Tesi: falli intenzionali di fine partita NBA
# Modelli predittivi e valutazione (capitolo 6 della tesi)
#
# Versione allineata al corso di Data Mining. Rispetto alla versione
# semplificata cambiano sei cose:
#   1. k-NN: k scelto con l'errore di classificazione piu' basso (soglia
#      0,5), provando tutti i k da 3 a 50; a parita' di errore il k piu'
#      alto (come nello script K-NN.R del corso)
#   2. albero: potatura con il cp che da' l'errore di validazione
#      incrociata piu' basso, come nelle slide del corso ("albero").
#      Per confronto resta anche l'albero potato con la regola "minimo +
#      un errore standard" ("albero 1-SE"), piu' piccolo: entra in tutte
#      le tabelle e i grafici come un modello in piu'
#   3. due modelli in piu': analisi discriminante lineare (LDA) e
#      quadratica (QDA), pacchetto MASS
#   4. una metrica in piu': log-loss
#   5. grafico degli errori al variare della soglia (errore totale, falsi
#      negativi, falsi positivi), come nelle slide; la soglia di Youden
#      resta nella tabella accanto alla soglia 0,5
#   6. confronto training / test: errore, AUC e log-loss di ogni modello
#      su training e test; errore dell'albero al crescere delle foglie
#
# Resta uguale: divisione per partita (75% training, 25% test) e
# validazione incrociata a 10 gruppi di partite.
#
# I risultati vanno nella cartella "risultati_modelli".
#
# Pacchetti: install.packages(c("dplyr", "ggplot2", "rpart", "class",
#                               "randomForest", "MASS"))
# rpart.plot e' opzionale: solo per il disegno dell'albero.
# MASS non viene caricato con library() per non coprire funzioni di dplyr:
# si usa MASS::lda e MASS::qda.
# =====================================================================

suppressMessages(library(dplyr))
library(ggplot2)
library(rpart)
library(class)
suppressMessages(library(randomForest))
stopifnot(requireNamespace("MASS", quietly = TRUE))

# setwd("percorso/della/cartella/codice")   # cartella che contiene questi script

DATI <- "dati"
USCITA <- "risultati_modelli"
dir.create(USCITA, showWarnings = FALSE)
source("funzioni_comuni.R", encoding = "UTF-8")   # soglia di Kenter, gruppi di svantaggio, stile dei grafici, salva()

tab_possessi <- readRDS(file.path(DATI, "tab_possessi.rds"))
stopifnot(nrow(tab_possessi) == 13156)

# ---------------------------------------------------------------------
# Impostazioni
# ---------------------------------------------------------------------

N_GRUPPI_CV <- 10
N_ALBERI <- 500
K_GRIGLIA <- 3:50
VARIABILI <- c("sec_inizio", "svantaggio", "d_kenter", "bonus", "stagione", "supplementare")
MODELLI <- c("logistica", "LDA", "QDA", "albero", "albero 1-SE", "k-NN", "random forest")

# Formule dei modelli
FORMULA_LOG <- y ~ (sec_inizio + I(sec_inizio^2)) * factor(svantaggio) + bonus + factor(stagione) + supplementare
FORMULA_LOG_SENZA_STAGIONE <- y ~ (sec_inizio + I(sec_inizio^2)) * factor(svantaggio) + bonus + supplementare
FORMULA_TEMPO <- y ~ sec_inizio + I(sec_inizio^2)
FORMULA_ALBERO <- classe ~ sec_inizio + svantaggio + d_kenter + bonus + stagione + supplementare
# Analisi discriminante: senza d_kenter, che e' quasi una combinazione
# lineare di tempo e svantaggio (come nella logistica)
FORMULA_DA <- classe ~ sec_inizio + svantaggio + bonus + stagione + supplementare
FORMULA_DA_SENZA_STAGIONE <- classe ~ sec_inizio + svantaggio + bonus + supplementare

# ---------------------------------------------------------------------
# 1. Dati: una tabella per definizione di fallo
# ---------------------------------------------------------------------

prepara <- function(definizione) {
  if (definizione == "stretta") {
    d <- filter(tab_possessi, !gia_fallo)
    risposta <- d$y
  } else {
    d <- filter(tab_possessi, !gia_fallo_estesa)
    risposta <- d$y_estesa
  }
  data.frame(
    game_id = d$game_id,
    stagione = d$stagione,
    sec_inizio = d$sec_inizio,
    svantaggio = d$svantaggio,
    d_kenter = d$sec_inizio - soglia_kenter(d$svantaggio),
    bonus = as.integer(d$avversario_in_bonus),
    supplementare = as.integer(d$supplementare),
    gruppo = gruppo_svantaggio(d$svantaggio),
    y = as.integer(risposta),
    classe = factor(ifelse(risposta == 1, "si", "no"), levels = c("no", "si"))
  )
}
dati <- list(stretta = prepara("stretta"), estesa = prepara("estesa"))
stopifnot(nrow(dati$stretta) == sum(!tab_possessi$gia_fallo))

# ---------------------------------------------------------------------
# 2. Divisione per partita: 75% training, 25% test, 10 gruppi per la CV
#    (stesso seme della versione precedente: stesse partite nel test)
# ---------------------------------------------------------------------

set.seed(2026)
partite <- sort(unique(tab_possessi$game_id))
partite_test <- sample(partite, round(0.25 * length(partite)))
partite_training <- setdiff(partite, partite_test)
gruppo_cv <- sample(rep(1:N_GRUPPI_CV, length.out = length(partite_training)))
names(gruppo_cv) <- partite_training

# Tabella del campione
p1 <- NULL
for (def in names(dati)) {
  for (parte in c("training", "test")) {
    ids <- if (parte == "training") partite_training else partite_test
    sub <- dati[[def]][dati[[def]]$game_id %in% ids, ]
    p1 <- rbind(p1, data.frame(definizione = def, parte = parte,
                               partite = length(unique(sub$game_id)),
                               possessi = nrow(sub), falli = sum(sub$y)))
  }
}
p1$quota_falli <- round(100 * p1$falli / p1$possessi, 1)
p1 <- p1[, c("definizione", "quota_falli", "parte", "partite", "possessi", "falli")]
print(p1, row.names = FALSE)

# ---------------------------------------------------------------------
# 3. Funzioni di valutazione
# ---------------------------------------------------------------------

# Errore di classificazione con soglia 0,5 (come calc_class_err del corso)
errore_class <- function(p, y) mean((p >= 0.5) != y)

# AUC: probabilita' che un possesso con fallo riceva una stima piu' alta
# di un possesso senza fallo (formula di Mann-Whitney)
auc <- function(p, y) {
  r <- rank(p)
  n1 <- sum(y == 1)
  n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Log-loss: media di -(y ln p + (1 - y) ln(1 - p)). Le probabilita' uguali
# a 0 o a 1 (albero, k-NN, random forest) vengono portate a 1e-15 e
# 1 - 1e-15, altrimenti il logaritmo sarebbe infinito.
logloss <- function(p, y) {
  p <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}

# Curva ROC: una riga per ogni soglia distinta, dalla stima piu' alta
curva_roc <- function(p, y) {
  o <- order(p, decreasing = TRUE)
  ps <- p[o]
  ys <- y[o]
  ultimo <- c(ps[-1] != ps[-length(ps)], TRUE)
  data.frame(soglia = ps[ultimo],
             tpr = cumsum(ys)[ultimo] / sum(y == 1),
             fpr = cumsum(1 - ys)[ultimo] / sum(y == 0))
}

# Soglia di Youden: quella che massimizza sensibilita' + specificita' - 1
soglia_youden <- function(p, y) {
  cr <- curva_roc(p, y)
  cr$soglia[which.max(cr$tpr + (1 - cr$fpr) - 1)]
}

# Matrice di confusione e metriche con una soglia
metriche <- function(p, y, soglia) {
  prev <- as.integer(p >= soglia)
  vp <- sum(prev == 1 & y == 1)
  fp <- sum(prev == 1 & y == 0)
  vn <- sum(prev == 0 & y == 0)
  fn <- sum(prev == 0 & y == 1)
  sens <- vp / (vp + fn)
  spec <- vn / (vn + fp)
  prec <- if (vp + fp > 0) vp / (vp + fp) else NA
  data.frame(soglia = round(soglia, 3), veri_positivi = vp, falsi_positivi = fp,
             veri_negativi = vn, falsi_negativi = fn,
             sensibilita = round(100 * sens, 1), specificita = round(100 * spec, 1),
             accuratezza = round(100 * (vp + vn) / length(y), 1),
             precisione = round(100 * prec, 1),
             F1 = round(2 * prec * sens / (prec + sens), 3))
}

# Errori al variare della soglia (grafico delle slide sulle metriche):
# errore totale, falsi negativi (falli non previsti / falli) e
# falsi positivi (falli previsti a torto / possessi senza fallo)
errori_soglia <- function(p, y) {
  soglie <- seq(0, 1, by = 0.01)
  out <- NULL
  for (s in soglie) {
    prev <- as.integer(p >= s)
    out <- rbind(out, data.frame(
      soglia = s,
      errore = c(mean(prev != y),
                 sum(prev == 0 & y == 1) / sum(y == 1),
                 sum(prev == 1 & y == 0) / sum(y == 0)),
      tipo = c("errore totale", "falsi negativi", "falsi positivi")))
  }
  out
}

# ---------------------------------------------------------------------
# 4. Modelli: come si stimano e come si prevede
# ---------------------------------------------------------------------

# Logistica. Gli avvisi di glm vengono nascosti, come nella versione precedente.
stima_logistica <- function(d, formula = FORMULA_LOG) {
  suppressWarnings(glm(formula, family = binomial, data = d))
}

# Analisi discriminante lineare e quadratica: probabilita' a posteriori
# della classe "si". Probabilita' a priori = quote delle classi nel training.
prev_lda <- function(tr, nuovi, formula = FORMULA_DA) {
  predict(MASS::lda(formula, data = tr), nuovi)$posterior[, "si"]
}
prev_qda <- function(tr, nuovi, formula = FORMULA_DA) {
  predict(MASS::qda(formula, data = tr), nuovi)$posterior[, "si"]
}

# Albero grande con CV per partita, poi due potature:
#   "albero"      cp con l'errore di validazione incrociata piu' basso
#                 (regola del corso; a parita', l'albero piu' piccolo)
#   "albero 1-SE" l'albero piu' piccolo con errore entro un errore
#                 standard dal minimo
albero_scelto <- function(d, gruppi) {
  grande <- rpart(FORMULA_ALBERO, data = d, method = "class",
                  control = rpart.control(cp = 0.0005, minsplit = 20, xval = gruppi))
  tab <- grande$cptable
  scelta <- which.min(tab[, "xerror"])
  limite <- tab[scelta, "xerror"] + tab[scelta, "xstd"]
  scelta_1se <- min(which(tab[, "xerror"] <= limite))
  list(albero = prune(grande, cp = tab[scelta, "CP"]),
       albero_1se = prune(grande, cp = tab[scelta_1se, "CP"]),
       grande = grande,
       tabella = tab,
       cp = tab[scelta, "CP"],
       cp_1se = tab[scelta_1se, "CP"])
}

# Albero con cp fisso (per le validazioni e per la stagione nuova)
albero_fisso <- function(d, cp) {
  rpart(FORMULA_ALBERO, data = d, method = "class",
        control = rpart.control(cp = cp, minsplit = 20, xval = 0))
}

# k-NN: variabili standardizzate con media e deviazione standard del training
knn_prev <- function(tr, nuovi, k) {
  media <- colMeans(tr[, VARIABILI])
  dev_st <- apply(tr[, VARIABILI], 2, sd)
  xtr <- scale(tr[, VARIABILI], media, dev_st)
  xnu <- scale(nuovi[, VARIABILI], media, dev_st)
  pr <- knn(xtr, xnu, cl = tr$classe, k = k, prob = TRUE)
  quota <- attr(pr, "prob")   # quota di voti della classe vincente
  ifelse(pr == "si", quota, 1 - quota)
}

# Random forest (500 alberi)
stima_foresta <- function(d) {
  randomForest(x = d[, VARIABILI], y = d$classe, ntree = N_ALBERI, importance = TRUE)
}

# Previsioni fuori campione: ogni gruppo di partite e' previsto da un
# modello stimato sugli altri gruppi. 'prevedi' riceve (training, nuovi).
previsioni_cv <- function(tr, gruppo, prevedi) {
  out <- numeric(nrow(tr))
  for (g in 1:N_GRUPPI_CV) {
    out[gruppo == g] <- prevedi(tr[gruppo != g, ], tr[gruppo == g, ])
  }
  out
}

# ---------------------------------------------------------------------
# 5. Stima, scelta degli iperparametri e valutazione, per definizione
# ---------------------------------------------------------------------

risultati <- list(); roc <- list(); per_gruppo <- list(); robust <- list()
riferimento <- list(); or_log <- list(); vif <- list(); cp_tab <- list()
knn_cv <- list(); importanza <- list(); regole <- c()
soglie_tab <- list(); tr_te <- list(); albero_dim <- list()

for (def in names(dati)) {
  set.seed(2026)   # stesso seme per ogni definizione
  d <- dati[[def]]
  tr <- d[d$game_id %in% partite_training, ]
  te <- d[d$game_id %in% partite_test, ]
  g_tr <- unname(gruppo_cv[as.character(tr$game_id)])
  cat("\n==== Definizione", def, ": training", nrow(tr), "possessi, test", nrow(te), "\n")

  # --- 1. Logistica
  m_log <- stima_logistica(tr)
  oof_log <- previsioni_cv(tr, g_tr, function(a, b) {
    predict(stima_logistica(a), b, type = "response")
  })
  p_log <- predict(m_log, te, type = "response")
  ptr_log <- predict(m_log, tr, type = "response")

  # Odds ratio e VIF sul campione completo
  m_tutto <- stima_logistica(d)
  cf <- summary(m_tutto)$coefficients
  righe <- c("bonus", "factor(stagione)2024", "factor(stagione)2025",
             "factor(stagione)2026", "supplementare")
  or_log[[def]] <- data.frame(definizione = def, variabile = righe,
                              odds_ratio = round(exp(cf[righe, 1]), 3),
                              ic_basso = round(exp(cf[righe, 1] - 1.96 * cf[righe, 2]), 3),
                              ic_alto = round(exp(cf[righe, 1] + 1.96 * cf[righe, 2]), 3),
                              p_valore = signif(cf[righe, 4], 3))

  # VIF: per ogni variabile, R2 della regressione sulle altre
  vars_vif <- c("sec_inizio", "svantaggio", "bonus", "stagione", "supplementare")
  valori_vif <- c()
  for (v in vars_vif) {
    altre <- setdiff(vars_vif, v)
    r2 <- summary(lm(d[[v]] ~ ., data = d[altre]))$r.squared
    valori_vif <- c(valori_vif, round(1 / (1 - r2), 2))
  }
  vif[[def]] <- data.frame(definizione = def, variabile = vars_vif, VIF = valori_vif)

  # --- 2. Analisi discriminante lineare e quadratica
  oof_lda <- previsioni_cv(tr, g_tr, prev_lda)
  p_lda <- prev_lda(tr, te)
  ptr_lda <- prev_lda(tr, tr)
  oof_qda <- previsioni_cv(tr, g_tr, prev_qda)
  p_qda <- prev_qda(tr, te)
  ptr_qda <- prev_qda(tr, tr)

  # --- 3. Albero
  alb <- albero_scelto(tr, g_tr)
  m_alb <- alb$albero
  m_alb1 <- alb$albero_1se
  cp_scelto <- alb$cp
  cp_1se <- alb$cp_1se
  tab_cp <- alb$tabella
  cp_tab[[def]] <- data.frame(definizione = def, round(tab_cp, 5),
                              scelto = abs(tab_cp[, "CP"] - cp_scelto) < 1e-12,
                              scelto_1se = abs(tab_cp[, "CP"] - cp_1se) < 1e-12,
                              row.names = NULL)
  oof_alb <- previsioni_cv(tr, g_tr, function(a, b) {
    predict(albero_fisso(a, cp_scelto), b, type = "prob")[, "si"]
  })
  p_alb <- predict(m_alb, te, type = "prob")[, "si"]
  ptr_alb <- predict(m_alb, tr, type = "prob")[, "si"]
  oof_alb1 <- previsioni_cv(tr, g_tr, function(a, b) {
    predict(albero_fisso(a, cp_1se), b, type = "prob")[, "si"]
  })
  p_alb1 <- predict(m_alb1, te, type = "prob")[, "si"]
  ptr_alb1 <- predict(m_alb1, tr, type = "prob")[, "si"]

  # Errore dell'albero al crescere delle foglie: training, validazione
  # incrociata e test. xerror di rpart e' relativo all'errore della radice
  # (quota di falli nel training), quindi lo si moltiplica per quella quota.
  dim_alb <- NULL
  for (i in 1:nrow(tab_cp)) {
    a <- prune(alb$grande, cp = tab_cp[i, "CP"])
    dim_alb <- rbind(dim_alb, data.frame(
      definizione = def,
      foglie = tab_cp[i, "nsplit"] + 1,
      errore_training = round(100 * mean(predict(a, tr, type = "class") != tr$classe), 2),
      errore_cv = round(100 * tab_cp[i, "xerror"] * mean(tr$y), 2),
      errore_test = round(100 * mean(predict(a, te, type = "class") != te$classe), 2),
      scelto = abs(tab_cp[i, "CP"] - cp_scelto) < 1e-12,
      scelto_1se = abs(tab_cp[i, "CP"] - cp_1se) < 1e-12))
  }
  albero_dim[[def]] <- dim_alb

  # Regole e disegno dei due alberi
  alberi <- list(list(m = m_alb, cp = cp_scelto, nome = "errore minimo", file = "p3_albero_"),
                 list(m = m_alb1, cp = cp_1se, nome = "minimo + un errore standard", file = "p3_albero_1se_"))
  for (x in alberi) {
    titolo <- paste0("Albero potato (", x$nome, "), definizione ", def)
    regole <- c(regole,
                paste0("===== ", titolo, " (cp = ", signif(x$cp, 3),
                       ", foglie = ", sum(x$m$frame$var == "<leaf>"), ")"),
                capture.output(print(x$m)), "")
    png(file.path(USCITA, paste0(x$file, def, ".png")), width = 2200, height = 1300, res = 150)
    if (requireNamespace("rpart.plot", quietly = TRUE)) {
      rpart.plot::rpart.plot(x$m, type = 4, extra = 106, under = TRUE, faclen = 0, tweak = 1.1, main = titolo)
    } else {
      plot(x$m, uniform = TRUE, margin = 0.08, main = titolo)
      text(x$m, use.n = TRUE, all = TRUE, cex = 0.7)
    }
    dev.off()
  }

  # --- 4. k-NN: k con l'errore di classificazione piu' basso in
  #        validazione incrociata; a parita' di errore il k piu' alto
  oof_knn <- matrix(NA_real_, nrow(tr), length(K_GRIGLIA))
  for (g in 1:N_GRUPPI_CV) {
    for (j in seq_along(K_GRIGLIA)) {
      oof_knn[g_tr == g, j] <- knn_prev(tr[g_tr != g, ], tr[g_tr == g, ], K_GRIGLIA[j])
    }
  }
  errore_k <- apply(oof_knn, 2, function(p) errore_class(p, tr$y))
  auc_k <- apply(oof_knn, 2, function(p) auc(p, tr$y))
  scelta_k <- max(which(errore_k == min(errore_k)))
  k_scelto <- K_GRIGLIA[scelta_k]
  knn_cv[[def]] <- data.frame(definizione = def, k = K_GRIGLIA,
                              errore_cv = round(100 * errore_k, 2),
                              auc_cv = round(auc_k, 4),
                              scelto = K_GRIGLIA == k_scelto)
  oof_k <- oof_knn[, scelta_k]
  p_knn <- knn_prev(tr, te, k_scelto)
  ptr_knn <- knn_prev(tr, tr, k_scelto)
  cat("k scelto:", k_scelto, " cp dell'albero:", signif(cp_scelto, 3),
      " foglie:", sum(m_alb$frame$var == "<leaf>"),
      " foglie con la regola 1-SE:", sum(m_alb1$frame$var == "<leaf>"), "\n")

  # --- 5. Random forest
  m_rf <- stima_foresta(tr)
  oof_rf <- m_rf$votes[, "si"]          # voti out-of-bag
  p_rf <- predict(m_rf, te[, VARIABILI], type = "prob")[, "si"]
  ptr_rf <- predict(m_rf, tr[, VARIABILI], type = "prob")[, "si"]
  imp <- importance(m_rf)
  importanza[[def]] <- data.frame(definizione = def, variabile = rownames(imp),
                                  diminuzione_accuratezza = round(imp[, "MeanDecreaseAccuracy"], 2),
                                  diminuzione_gini = round(imp[, "MeanDecreaseGini"], 2))

  # --- 6. Valutazione sul test
  previsioni <- list(
    logistica = list(oof = oof_log, test = p_log, training = ptr_log),
    LDA = list(oof = oof_lda, test = p_lda, training = ptr_lda),
    QDA = list(oof = oof_qda, test = p_qda, training = ptr_qda),
    albero = list(oof = oof_alb, test = p_alb, training = ptr_alb),
    `albero 1-SE` = list(oof = oof_alb1, test = p_alb1, training = ptr_alb1),
    `k-NN` = list(oof = oof_k, test = p_knn, training = ptr_knn),
    `random forest` = list(oof = oof_rf, test = p_rf, training = ptr_rf)
  )
  for (mod in names(previsioni)) {
    p_oof <- previsioni[[mod]]$oof
    p_te <- previsioni[[mod]]$test
    p_tr <- previsioni[[mod]]$training
    s_y <- soglia_youden(p_oof, tr$y)
    m_metr <- rbind(cbind(metriche(p_te, te$y, 0.5), tipo_soglia = "0,5"),
                    cbind(metriche(p_te, te$y, s_y), tipo_soglia = "Youden (training)"))
    risultati[[paste(def, mod)]] <- data.frame(definizione = def, modello = mod,
                                               auc_test = round(auc(p_te, te$y), 4),
                                               logloss_test = round(logloss(p_te, te$y), 4),
                                               m_metr, row.names = NULL)

    cr <- curva_roc(p_te, te$y)
    roc[[paste(def, mod)]] <- data.frame(definizione = def, modello = mod,
                                         fpr = c(0, cr$fpr), tpr = c(0, cr$tpr))

    soglie_tab[[paste(def, mod)]] <- data.frame(definizione = def, modello = mod,
                                                errori_soglia(p_te, te$y))

    # training contro test (soglia 0,5). Per k-NN e random forest il
    # training e' previsto da un modello che contiene gia' quei possessi.
    tr_te[[paste(def, mod)]] <- data.frame(
      definizione = def, modello = mod,
      errore_training = round(100 * errore_class(p_tr, tr$y), 2),
      errore_test = round(100 * errore_class(p_te, te$y), 2),
      auc_training = round(auc(p_tr, tr$y), 4),
      auc_test = round(auc(p_te, te$y), 4),
      logloss_training = round(logloss(p_tr, tr$y), 4),
      logloss_test = round(logloss(p_te, te$y), 4),
      # previsioni "sicure e sbagliate" sul test: sono quelle che fanno
      # salire molto la log-loss
      test_falli_con_prob_0 = sum(p_te == 0 & te$y == 1),
      test_non_falli_con_prob_1 = sum(p_te == 1 & te$y == 0))

    righe_gr <- lapply(GRUPPI, function(g) {
      s <- te$gruppo == g
      data.frame(gruppo = g, possessi = sum(s), falli = sum(te$y[s]),
                 auc_test = round(auc(p_te[s], te$y[s]), 4))
    })
    per_gruppo[[paste(def, mod)]] <- data.frame(definizione = def, modello = mod,
                                                do.call(rbind, righe_gr))
  }

  # Riferimento: un modello che dice sempre "no". Per la log-loss il
  # riferimento e' dare a tutti i possessi la quota di falli del training.
  quota_tr <- rep(mean(tr$y), nrow(te))
  risultati[[paste(def, "sempre no")]] <- data.frame(
    definizione = def, modello = "sempre no (riferimento)", auc_test = 0.5,
    logloss_test = round(logloss(quota_tr, te$y), 4),
    metriche(rep(0, nrow(te)), te$y, 0.5), tipo_soglia = "-")

  # --- 7. Stagione nuova: training 2023-2025, test 2026 (stessi iperparametri)
  tr_s <- d[d$stagione != 2026, ]
  te_s <- d[d$stagione == 2026, ]
  auc_log_s <- auc(predict(stima_logistica(tr_s, FORMULA_LOG_SENZA_STAGIONE), te_s, type = "response"),
                   te_s$y)
  auc_lda_s <- auc(prev_lda(tr_s, te_s, FORMULA_DA_SENZA_STAGIONE), te_s$y)
  auc_qda_s <- auc(prev_qda(tr_s, te_s, FORMULA_DA_SENZA_STAGIONE), te_s$y)
  auc_alb_s <- auc(predict(albero_fisso(tr_s, cp_scelto), te_s, type = "prob")[, "si"], te_s$y)
  auc_alb1_s <- auc(predict(albero_fisso(tr_s, cp_1se), te_s, type = "prob")[, "si"], te_s$y)
  auc_knn_s <- auc(knn_prev(tr_s, te_s, k_scelto), te_s$y)
  auc_rf_s <- auc(predict(stima_foresta(tr_s), te_s[, VARIABILI], type = "prob")[, "si"], te_s$y)
  robust[[def]] <- data.frame(
    definizione = def,
    modello = MODELLI,
    possessi_test_2026 = nrow(te_s),
    falli_test_2026 = sum(te_s$y),
    auc_test_2026 = round(c(auc_log_s, auc_lda_s, auc_qda_s, auc_alb_s, auc_alb1_s, auc_knn_s, auc_rf_s), 4)
  )

  # --- 8. Riferimento: logistica con il solo tempo
  p_tempo <- predict(stima_logistica(tr, FORMULA_TEMPO), te, type = "response")
  p_tempo_s <- predict(stima_logistica(tr_s, FORMULA_TEMPO), te_s, type = "response")
  auc_gruppi <- function(p) sapply(GRUPPI, function(g) auc(p[te$gruppo == g], te$y[te$gruppo == g]))
  g_tempo <- auc_gruppi(p_tempo)
  g_log <- auc_gruppi(p_log)
  riferimento[[def]] <- data.frame(
    definizione = def,
    modello = c("solo tempo", "logistica completa"),
    auc_test = round(c(auc(p_tempo, te$y), auc(p_log, te$y)), 5),
    auc_1_3 = round(c(g_tempo[1], g_log[1]), 5),
    auc_4_6 = round(c(g_tempo[2], g_log[2]), 5),
    auc_7_9 = round(c(g_tempo[3], g_log[3]), 5),
    auc_test_2026 = c(round(auc(p_tempo_s, te_s$y), 5), round(auc_log_s, 4)),
    row.names = NULL
  )
}

p6 <- do.call(rbind, risultati); rownames(p6) <- NULL
p7_gruppi <- do.call(rbind, per_gruppo); rownames(p7_gruppi) <- NULL
p7_stagione <- do.call(rbind, robust); rownames(p7_stagione) <- NULL
p8 <- do.call(rbind, riferimento); rownames(p8) <- NULL
p9 <- do.call(rbind, tr_te); rownames(p9) <- NULL
p9_albero <- do.call(rbind, albero_dim); rownames(p9_albero) <- NULL
knn_df <- do.call(rbind, knn_cv); rownames(knn_df) <- NULL
imp_df <- do.call(rbind, importanza); rownames(imp_df) <- NULL
soglie_df <- do.call(rbind, soglie_tab); rownames(soglie_df) <- NULL

cat("\nPunto 6. Metriche sul test\n"); print(p6)
cat("\nPunto 7. Robustezza: training 2023-2025, test 2026\n"); print(p7_stagione, row.names = FALSE)
cat("\nPunto 8. Riferimento: logistica con il solo tempo\n"); print(p8, row.names = FALSE)
cat("\nPunto 9. Training contro test\n"); print(p9, row.names = FALSE)
cat("\nPunto 9. Albero: errore al crescere delle foglie\n"); print(p9_albero, row.names = FALSE)

# ---------------------------------------------------------------------
# 6. Grafici
# ---------------------------------------------------------------------

livelli_def <- c("stretta", "estesa")

roc_df <- do.call(rbind, roc)
roc_df$definizione <- factor(roc_df$definizione, levels = livelli_def)
roc_df$modello <- factor(roc_df$modello, levels = MODELLI)
g_roc <- ggplot(roc_df, aes(x = fpr, y = tpr, colour = modello)) +
  geom_abline(linetype = "dashed", colour = "grey60") +
  geom_path(linewidth = 0.9) +
  facet_wrap(~ definizione, labeller = label_both) +
  coord_equal() +
  labs(title = "Curve ROC sul test", x = "1 - specificità (falsi positivi)",
       y = "Sensibilità (veri positivi)", colour = NULL) +
  tema
salva("p6_roc.png", g_roc, larghezza = 11, altezza = 6.5)

# Errori al variare della soglia: un grafico per definizione
for (def in livelli_def) {
  sd_def <- soglie_df[soglie_df$definizione == def, ]
  sd_def$modello <- factor(sd_def$modello, levels = MODELLI)
  g_soglia <- ggplot(sd_def, aes(x = soglia, y = 100 * errore, colour = tipo, linetype = tipo)) +
    geom_line(linewidth = 0.9) +
    geom_vline(xintercept = 0.5, colour = "grey50", linetype = "dotted") +
    facet_wrap(~ modello) +
    scale_colour_manual(values = c("errore totale" = "black", "falsi negativi" = "blue",
                                   "falsi positivi" = "orange")) +
    scale_linetype_manual(values = c("errore totale" = "solid", "falsi negativi" = "dashed",
                                     "falsi positivi" = "dashed")) +
    labs(title = paste("Errori sul test al variare della soglia, definizione", def),
         x = "Soglia sulla probabilità stimata di fallo", y = "Errore (%)",
         colour = NULL, linetype = NULL) +
    tema
  salva(paste0("p6_errori_soglia_", def, ".png"), g_soglia, larghezza = 11, altezza = 7)
}

# k-NN: errore di validazione incrociata al variare di k
knn_plot <- knn_df
knn_plot$definizione <- factor(knn_plot$definizione, levels = livelli_def)
g_knn <- ggplot(knn_plot, aes(x = k, y = errore_cv)) +
  geom_line(colour = "dodgerblue", linewidth = 0.8) +
  geom_point(colour = "dodgerblue", size = 1.5) +
  geom_point(data = knn_plot[knn_plot$scelto, ], colour = "darkorange", size = 4) +
  facet_wrap(~ definizione, labeller = label_both, scales = "free_y") +
  labs(title = "k-NN: errore di classificazione al variare di k",
       x = "k, numero di vicini", y = "Errore in validazione incrociata (%)") +
  tema
salva("p4_knn_cv.png", g_knn, larghezza = 11, altezza = 5.5)

# Albero: errore al crescere delle foglie (formato lungo per il grafico)
alb_lungo <- rbind(
  data.frame(definizione = p9_albero$definizione, foglie = p9_albero$foglie,
             insieme = "training", errore = p9_albero$errore_training),
  data.frame(definizione = p9_albero$definizione, foglie = p9_albero$foglie,
             insieme = "validazione incrociata", errore = p9_albero$errore_cv),
  data.frame(definizione = p9_albero$definizione, foglie = p9_albero$foglie,
             insieme = "test", errore = p9_albero$errore_test)
)
alb_lungo$definizione <- factor(alb_lungo$definizione, levels = livelli_def)
scelti <- p9_albero[p9_albero$scelto | p9_albero$scelto_1se, ]
scelti$definizione <- factor(scelti$definizione, levels = livelli_def)
g_alb <- ggplot(alb_lungo, aes(x = foglie, y = errore, colour = insieme)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  geom_vline(data = scelti, aes(xintercept = foglie), linetype = "dotted", colour = "grey40") +
  facet_wrap(~ definizione, labeller = label_both, scales = "free_y") +
  labs(title = "Albero: errore al crescere delle foglie",
       x = "Numero di foglie (linee tratteggiate: i due alberi scelti)",
       y = "Errore di classificazione (%)", colour = NULL) +
  tema
salva("p9_albero_dimensione.png", g_alb, larghezza = 11, altezza = 5.5)

imp_plot <- imp_df
imp_plot$definizione <- factor(imp_plot$definizione, levels = livelli_def)
g_imp <- ggplot(imp_plot, aes(x = reorder(variabile, diminuzione_accuratezza),
                              y = diminuzione_accuratezza)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  facet_wrap(~ definizione, labeller = label_both) +
  labs(title = "Random forest: importanza delle variabili",
       x = NULL, y = "Diminuzione media dell'accuratezza") +
  tema
salva("p5_rf_importanza.png", g_imp, larghezza = 10, altezza = 5.5)

# ---------------------------------------------------------------------
# 7. Salvataggio dei file
# ---------------------------------------------------------------------

tabelle <- list(
  "p1_campione.csv" = p1,
  "p2_logistica_or.csv" = do.call(rbind, or_log),
  "p2_vif.csv" = do.call(rbind, vif),
  "p3_albero_cp.csv" = do.call(rbind, cp_tab),
  "p4_knn_cv.csv" = knn_df,
  "p5_rf_importanza.csv" = imp_df,
  "p6_metriche.csv" = p6,
  "p7_robustezza_stagione.csv" = p7_stagione,
  "p7_robustezza_gruppi.csv" = p7_gruppi,
  "p8_riferimento_tempo.csv" = p8,
  "p9_training_test.csv" = p9,
  "p9_albero_dimensione.csv" = p9_albero
)
for (nome in names(tabelle)) {
  write.csv(tabelle[[nome]], file.path(USCITA, nome), row.names = FALSE)
}
writeLines(regole, file.path(USCITA, "p3_regole_albero.txt"))

cat("\nModelli predittivi completati. File salvati in", normalizePath(USCITA), "\n")

