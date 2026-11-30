# =====================================================================
# Tesi: falli intenzionali di fine partita NBA
# Confronto con la soglia di Kenter (capitolo 5 della tesi)
# =====================================================================
#
# Usa i file prodotti da 1_preparazione_dati.R nella cartella "dati":
#   tab_falli.rds      una riga per fallo (primo_fallo_stretta e
#                      primo_fallo_estesa = primo fallo della squadra nel periodo)
#   tab_possessi.rds   una riga per possesso con la difesa sotto di 1-9
#   pbp_finali.rds     eventi degli ultimi 2 minuti (serve per la fine di
#                      ogni possesso)
#
# REGOLA FISSA: solo gli ultimi 2 minuti del 4° quarto e dei supplementari.
# Il primo fallo si conta per partita, squadra e periodo.
# Svantaggio 1-9 punti, raggruppato per possessi di svantaggio: 1-3 punti
# (un possesso), 4-6 (due), 7-9 (tre). Le soglie e le curve restano per
# singolo svantaggio.
# Ogni analisi si fa con le due definizioni di fallo (stretta ed estesa).
#
# Soglia di Kenter (sezione 4 dell'articolo): la squadra sotto di p punti
# dovrebbe iniziare a fare fallo con t(p) = 13,82 + 10,32 × p secondi rimasti
# o meno; per p = 1 e 2 la formula non vale e il riferimento è 30 secondi.
# La formula è l'approssimazione lineare (retta di regressione) dei gradini
# della Figura 2 dell'articolo, che copre svantaggi da 0 a 14 punti.
# Nella stessa sezione Kenter scrive anche "sotto di 5: circa 45 secondi" e
# "sotto di 8: circa 90 secondi" (la formula dà 65,42 e 96,38): questi valori
# si usano come controllo di sensibilità (punto 4).
#
# Cosa produce, nella cartella "risultati_kenter":
#   p1_primo_fallo_margine.csv    primo fallo rispetto alla soglia, per
#                                 svantaggio e per gruppo (capitolo 5.1):
#                                 scostamento d = s - t(p), ritardo dalla
#                                 prima occasione con lo stesso svantaggio,
#                                 occasioni mancate con un altro svantaggio
#   p1_primo_fallo_stagione.csv   lo stesso per stagione
#   p1_primi_falli_stretta.png, p1_primi_falli_estesa.png
#   p2_possessi_oltre_soglia.csv  possessi che iniziano oltre la soglia e
#                                 quota con fallo: misura principale del
#                                 confronto con Kenter (capitolo 5.2)
#   p2_tempo_dalla_soglia.csv     lo stesso per tempo trascorso dalla soglia
#   p2_mai_fallo.csv              squadre in difesa oltre la soglia che non
#                                 fanno mai fallo nel periodo (capitolo 5.2)
#   p3_curve_stretta.png, p3_curve_estesa.png
#                                 curve di probabilità di fallo (capitolo 5.3)
#   p3_prob_soglia.csv            probabilità stimata a t(p), 15 s prima e dopo
#   p3_adattamento.csv            falli osservati e attesi dal modello per
#                                 svantaggio e fascia di 15 s
#   p3_bande_bootstrap.csv        banda al 95% normale e bootstrap a confronto
#   p3_confronto_modelli.csv      tempo lineare contro tempo + tempo al quadrato
#   p3_curve_lineare_stretta.png, p3_curve_lineare_estesa.png  (appendice)
#   p4_sensibilita_testo.csv      punti 1-3 con 45 s (p = 5) e 90 s (p = 8)
#
# Pacchetti: install.packages(c("dplyr", "ggplot2", "tidyr"))
# =====================================================================

suppressMessages(library(dplyr))
library(ggplot2)

# setwd("percorso/della/cartella/codice")   # cartella che contiene questi script

DATI <- "dati"
USCITA <- "risultati_kenter"
dir.create(USCITA, showWarnings = FALSE)
source("funzioni_comuni.R", encoding = "UTF-8")   # soglia di Kenter, gruppi di svantaggio, stile dei grafici, salva()

tab_falli <- readRDS(file.path(DATI, "tab_falli.rds"))
tab_possessi <- readRDS(file.path(DATI, "tab_possessi.rds"))
pbp_finali <- readRDS(file.path(DATI, "pbp_finali.rds"))

# Controllo: i conteggi devono tornare con le fasi 1 e 2
stopifnot(identical(as.numeric(table(tab_falli$stagione[tab_falli$stretta])), c(605, 562, 507, 456)),
          identical(as.numeric(table(tab_falli$stagione)), c(892, 799, 776, 743)),
          nrow(tab_possessi) == 13156)

# Controllo di sensibilità: valori scritti nel testo per p = 5 e p = 8
soglia_testo <- function(p) ifelse(p == 5, 45, ifelse(p == 8, 90, soglia_kenter(p)))

etichetta_p <- function(p) factor(paste("sotto di", p), levels = paste("sotto di", 1:9))

# ---------------------------------------------------------------------
# Prima occasione: il primo momento in cui la squadra può davvero fare
# fallo oltre la soglia
# ---------------------------------------------------------------------
# Per ogni squadra in difesa (partita, periodo, squadra) e per ogni
# svantaggio p si cerca il primo momento in cui è in difesa sotto di p con
# s <= t(p) (p = svantaggio a inizio possesso):
#   - possesso difensivo che inizia già oltre la soglia: occasione = inizio
#     del possesso;
#   - possesso difensivo in corso quando si supera la soglia (inizia prima,
#     finisce dopo): occasione = t(p).
# Il primo fallo si confronta con la prima occasione con lo STESSO
# svantaggio del fallo: se la squadra riduce lo svantaggio, per Kenter la
# soglia si sposta, quindi il ritardo riparte dalla nuova situazione. Così
# non si contano come ritardo i secondi in cui la squadra sotto attacca (non
# può fare fallo) e il ritardo dall'occasione non supera mai quello dalla
# soglia. Il non fare fallo con lo svantaggio precedente resta misurato dalle
# curve (punto 3) e dalle squadre che non fanno mai fallo (punto 2).
# Caso raro: lo svantaggio cambia dentro il possesso del fallo (tiri liberi
# per un tecnico o un flagrant, con la palla che resta all'attacco): allora
# l'occasione è il momento in cui lo svantaggio diventa p in quel possesso
# (al più tardi t(p)).

# sec_fine = secondi rimasti all'ultimo evento del possesso (da 1_preparazione_dati.R)
possessi <- tab_possessi
stopifnot("sec_fine" %in% names(possessi), !anyNA(possessi$sec_fine))

prima_occasione <- function(soglia) {
  possessi %>%
    mutate(t = soglia(svantaggio),
           occasione = case_when(sec_inizio <= t ~ sec_inizio,
                                 sec_fine < t ~ t,
                                 TRUE ~ NA_real_)) %>%
    filter(!is.na(occasione)) %>%
    group_by(game_id, periodo, squadra = difensore, svantaggio) %>%
    summarise(prima_occasione = max(occasione), .groups = "drop")
}

# per il caso raro: possesso di ogni evento e margine della squadra dopo
# ogni evento
eventi <- pbp_finali %>% select(game_id, sequence_number, sec, pos_id, home_team_id, home_score, away_score)
occasione_nel_possesso <- function(x, soglia) {
  # x: primi falli senza occasione valida (game_id, sequence_number, squadra,
  # svantaggio, secondi)
  if (nrow(x) == 0) return(numeric(0))
  sapply(seq_len(nrow(x)), function(i) {
    e <- eventi[eventi$game_id == x$game_id[i], ]
    pos <- e$pos_id[e$sequence_number == x$sequence_number[i]][1]
    marg <- ifelse(x$squadra[i] == e$home_team_id, e$home_score - e$away_score, e$away_score - e$home_score)
    s <- e$sec[e$pos_id == pos & marg == -x$svantaggio[i] & e$sec >= x$secondi[i]]
    if (length(s) == 0) NA_real_ else min(max(s), soglia(x$svantaggio[i]))
  })
}

# ---------------------------------------------------------------------
# Punto 1. Primo fallo di ogni squadra: scostamento dalla soglia
# ---------------------------------------------------------------------
# s = secondi rimasti al primo fallo, p = svantaggio in quel momento,
# d = s - t(p): positivo = la squadra inizia PRIMA della soglia (anticipa),
# negativo = inizia DOPO (ritarda), zero = esattamente alla soglia.
# Per i primi falli dopo la soglia si calcolano due ritardi:
#   ritardo dalla soglia    = t(p) - s (conta anche i secondi in cui la
#                             squadra attaccava o non era ancora sotto di p)
#   ritardo dall'occasione  = prima occasione con svantaggio p - s (è sempre
#                             <= ritardo dalla soglia)
# "in difesa alla soglia" = la prima occasione coincide con t(p), cioè la
# squadra era già in difesa sotto di p quando si è superata la soglia.
# "occasione mancata prima" = prima del fallo la squadra era già stata in
# difesa oltre la soglia con un altro svantaggio, senza fare fallo.
# ATTENZIONE: queste misure guardano solo le squadre che fanno fallo e il
# ritardo dall'occasione riparte a ogni cambio di svantaggio: dicono quanto
# aspetta, nella situazione finale, chi fa fallo. Il confronto principale
# con Kenter è nel punto 2 (possessi oltre la soglia con fallo) e nelle
# curve del punto 3.

primi_falli <- function(soglia) {
  x <- bind_rows(
    tab_falli %>% filter(primo_fallo_stretta) %>% mutate(definizione = "stretta"),
    tab_falli %>% filter(primo_fallo_estesa) %>% mutate(definizione = "estesa")
  ) %>%
    left_join(prima_occasione(soglia), by = c("game_id", "periodo", "squadra", "svantaggio")) %>%
    # valgono solo le occasioni prima del fallo (o nello stesso momento)
    mutate(prima_occasione = ifelse(prima_occasione >= secondi, prima_occasione, NA))
  da_cercare <- which(is.na(x$prima_occasione) & x$secondi < soglia(x$svantaggio))
  x$prima_occasione[da_cercare] <- occasione_nel_possesso(x[da_cercare, ], soglia)
  # occasione mancata: prima del fallo la squadra era già stata in difesa
  # oltre la soglia con un ALTRO svantaggio, senza fare fallo
  altre <- prima_occasione(soglia) %>% rename(sv_altro = svantaggio, occ_altro = prima_occasione)
  mancate <- merge(distinct(x, definizione, game_id, periodo, squadra, svantaggio, secondi), altre,
                   by = c("game_id", "periodo", "squadra")) %>%
    filter(sv_altro != svantaggio, occ_altro > secondi) %>%
    distinct(definizione, game_id, periodo, squadra) %>%
    mutate(occasione_mancata = TRUE)
  x <- x %>% left_join(mancate, by = c("definizione", "game_id", "periodo", "squadra")) %>%
    mutate(occasione_mancata = coalesce(occasione_mancata, FALSE))
  x %>%
    mutate(definizione = factor(definizione, levels = c("stretta", "estesa")),
           soglia = soglia(svantaggio),
           d = round(secondi - soglia, 2),
           rit_occasione = ifelse(d < 0, round(prima_occasione - secondi, 2), NA),
           in_difesa_alla_soglia = ifelse(d < 0, soglia - prima_occasione <= 0.05, NA),
           gruppo = gruppo_svantaggio(svantaggio))
}

riassunto_d <- function(x) {
  x %>% summarise(primi_falli = n(),
                  soglia = round(first(soglia), 2),
                  media_d = round(mean(d), 1),
                  q1_d = round(quantile(d, 0.25, type = 7), 1),
                  mediana_d = round(median(d), 1),
                  q3_d = round(quantile(d, 0.75, type = 7), 1),
                  prima = sum(d > 0),
                  alla_soglia = sum(d == 0),
                  dopo = sum(d < 0),
                  quota_prima = round(100 * prima / primi_falli, 1),
                  quota_dopo = round(100 * dopo / primi_falli, 1),
                  # solo primi falli dopo la soglia
                  mediana_rit_soglia = round(median(-d[d < 0]), 1),
                  mediana_rit_occasione = round(median(rit_occasione[d < 0], na.rm = TRUE), 1),
                  q1_rit_occasione = round(quantile(rit_occasione[d < 0], 0.25, type = 7, na.rm = TRUE), 1),
                  q3_rit_occasione = round(quantile(rit_occasione[d < 0], 0.75, type = 7, na.rm = TRUE), 1),
                  quota_in_difesa_alla_soglia = round(100 * mean(in_difesa_alla_soglia[d < 0], na.rm = TRUE), 1),
                  entro_5s_occasione = sum(rit_occasione[d < 0] <= 5, na.rm = TRUE),
                  quota_entro_5s_occasione = round(100 * entro_5s_occasione / dopo, 1),
                  occasione_mancata_prima = sum(occasione_mancata[d < 0]),
                  quota_occasione_mancata_prima = round(100 * occasione_mancata_prima / dopo, 1),
                  senza_occasione = sum(is.na(rit_occasione[d < 0])),
                  .groups = "drop")
}

# Tabella per svantaggio, per gruppo e per tutti gli svantaggi insieme
tabella_d <- function(x) {
  bind_rows(
    x %>% group_by(definizione, gruppo, svantaggio = as.character(svantaggio)) %>% riassunto_d(),
    x %>% group_by(definizione, gruppo) %>% riassunto_d() %>% mutate(svantaggio = "totale", soglia = NA),
    x %>% group_by(definizione) %>% riassunto_d() %>% mutate(gruppo = "tutti", svantaggio = "totale", soglia = NA)
  ) %>% arrange(definizione, gruppo, svantaggio)
}

pf <- primi_falli(soglia_kenter)
p1_margine <- tabella_d(pf)
p1_stagione <- pf %>% group_by(definizione, gruppo, stagione) %>% riassunto_d() %>%
  select(-soglia)
cat("\nPunto 1. Primo fallo rispetto alla soglia di Kenter, per svantaggio\n")
print(as.data.frame(p1_margine))
cat("\nPunto 1. Primo fallo rispetto alla soglia di Kenter, per stagione\n")
print(as.data.frame(p1_stagione))

# Controlli: le categorie sommano ai primi falli; ogni primo fallo dopo la
# soglia ha una prima occasione
stopifnot(all(p1_margine$prima + p1_margine$alla_soglia + p1_margine$dopo == p1_margine$primi_falli),
          sum(p1_margine$primi_falli[p1_margine$gruppo == "tutti" & p1_margine$definizione == "stretta"]) ==
            sum(tab_falli$primo_fallo_stretta),
          all(p1_margine$senza_occasione == 0))

# Grafico: secondi rimasti al primo fallo, con la soglia (una riga per
# gruppo di svantaggio)
grafico_primi <- function(def) {
  x <- pf %>% filter(definizione == def) %>% mutate(pannello = etichetta_p(svantaggio))
  soglie <- data.frame(pannello = etichetta_p(1:9), soglia = soglia_kenter(1:9))
  ggplot(x, aes(x = secondi)) +
    geom_histogram(binwidth = 5, boundary = 0, fill = "steelblue", colour = "white") +
    geom_vline(data = soglie, aes(xintercept = soglia), colour = "firebrick", linewidth = 1) +
    facet_wrap(~ pannello, ncol = 3, scales = "free_y") +
    scale_x_reverse(limits = c(120, 0), breaks = seq(0, 120, 30)) +
    labs(title = paste0("Primo fallo della squadra sotto (definizione ", def, ")"),
         subtitle = "Righe: uno, due e tre possessi di svantaggio. Linea rossa: soglia di Kenter (30 s per 1-2 punti).\nA sinistra della linea = prima della soglia",
         x = "Secondi rimasti nel periodo", y = "Primi falli (fasce di 5 s)") +
    tema
}
salva("p1_primi_falli_stretta.png", grafico_primi("stretta"), larghezza = 12, altezza = 9.5)
salva("p1_primi_falli_estesa.png", grafico_primi("estesa"), larghezza = 12, altezza = 9.5)

# ---------------------------------------------------------------------
# Punto 2. Squadre che non fanno mai fallo pur essendo oltre la soglia
# ---------------------------------------------------------------------
# Unità: squadra in difesa, per partita e periodo (game_id, periodo,
# difensore). È "oltre la soglia" se ha almeno un possesso difensivo che
# INIZIA con s <= t(p), con p = svantaggio a inizio possesso. Per ogni
# squadra si guarda se nel periodo fa almeno un fallo intenzionale (in
# qualunque possesso, anche prima della soglia). Lo svantaggio riportato è
# quello del primo possesso oltre la soglia.
# Attenzione: una squadra può non fare fallo anche perché recupera (pareggia
# o passa avanti) o va sotto di più di 9; la colonna "vittorie" aiuta a
# leggere il dato. Con svantaggi grandi e poco tempo si è nella zona che
# Kenter chiama "very little chance of comeback" (Figura 2), dove fare fallo
# o no cambia poco.

mai_fallo <- function(soglia) {
  bind_rows(
    tab_possessi %>% mutate(fallo = y == 1, definizione = "stretta"),
    tab_possessi %>% mutate(fallo = y_estesa == 1, definizione = "estesa")
  ) %>%
    mutate(definizione = factor(definizione, levels = c("stretta", "estesa")),
           oltre = sec_inizio <= soglia(svantaggio)) %>%
    arrange(definizione, game_id, pos_id) %>%
    group_by(definizione, game_id, periodo, difensore) %>%
    summarise(oltre_soglia = any(oltre),
              svantaggio = svantaggio[oltre][1],
              fa_fallo = any(fallo),
              fallo_prima_soglia = any(fallo & !oltre),
              vittoria = first(vittoria),
              .groups = "drop") %>%
    filter(oltre_soglia) %>%
    mutate(gruppo = gruppo_svantaggio(svantaggio))
}

riassunto_mai <- function(x) {
  x %>% summarise(squadre = n(),
                  fanno_fallo = sum(fa_fallo),
                  di_cui_prima_soglia = sum(fallo_prima_soglia),
                  mai_fallo = sum(!fa_fallo),
                  quota_mai_fallo = round(100 * mai_fallo / squadre, 1),
                  vittorie_mai_fallo = sum(vittoria & !fa_fallo),
                  .groups = "drop")
}

mf <- mai_fallo(soglia_kenter)
p2 <- bind_rows(
  mf %>% group_by(definizione, gruppo, svantaggio = as.character(svantaggio)) %>% riassunto_mai(),
  mf %>% group_by(definizione, gruppo) %>% riassunto_mai() %>% mutate(svantaggio = "totale"),
  mf %>% group_by(definizione) %>% riassunto_mai() %>% mutate(gruppo = "tutti", svantaggio = "totale")
) %>% arrange(definizione, gruppo, svantaggio)
cat("\nPunto 2. Squadre in difesa oltre la soglia: fanno fallo o no\n")
print(as.data.frame(p2))
stopifnot(all(p2$fanno_fallo + p2$mai_fallo == p2$squadre))

# Possessi oltre la soglia con fallo (misura principale del confronto)
# Unità: possesso difensivo che INIZIA oltre la soglia (s <= t(p), p =
# svantaggio a inizio possesso), prima del primo fallo della squadra nel
# periodo (lo stesso campione del modello). Se le squadre seguissero Kenter,
# farebbero fallo in quasi tutti questi possessi. Si riporta anche quanto
# tempo dopo la soglia inizia il possesso (t(p) - s).

possessi_oltre <- function(soglia) {
  bind_rows(
    tab_possessi %>% filter(!gia_fallo) %>% mutate(fallo = y == 1, definizione = "stretta"),
    tab_possessi %>% filter(!gia_fallo_estesa) %>% mutate(fallo = y_estesa == 1, definizione = "estesa")
  ) %>%
    mutate(definizione = factor(definizione, levels = c("stretta", "estesa")),
           soglia = soglia(svantaggio),
           dopo_soglia = soglia - sec_inizio) %>%
    filter(sec_inizio <= soglia) %>%
    mutate(gruppo = gruppo_svantaggio(svantaggio),
           da_soglia = cut(dopo_soglia, breaks = c(-Inf, 15, 30, 45, 60, Inf),
                           labels = c("0-15 s dopo la soglia", "15-30 s", "30-45 s", "45-60 s", "oltre 60 s")))
}
riassunto_oltre <- function(x) {
  x %>% summarise(possessi = n(), con_fallo = sum(fallo),
                  quota_con_fallo = round(100 * con_fallo / possessi, 1), .groups = "drop")
}

po <- possessi_oltre(soglia_kenter)
p2_oltre <- bind_rows(
  po %>% group_by(definizione, gruppo, svantaggio = as.character(svantaggio)) %>% riassunto_oltre(),
  po %>% group_by(definizione, gruppo) %>% riassunto_oltre() %>% mutate(svantaggio = "totale"),
  po %>% group_by(definizione) %>% riassunto_oltre() %>% mutate(gruppo = "tutti", svantaggio = "totale")
) %>% arrange(definizione, gruppo, svantaggio)
p2_tempo <- bind_rows(
  po %>% group_by(definizione, gruppo, da_soglia) %>% riassunto_oltre(),
  po %>% filter(svantaggio >= 4) %>% group_by(definizione, da_soglia) %>% riassunto_oltre() %>%
    mutate(gruppo = "4-9 punti"),
  po %>% group_by(definizione, da_soglia) %>% riassunto_oltre() %>% mutate(gruppo = "tutti")
) %>% arrange(definizione, gruppo, da_soglia)
cat("\nPunto 2. Possessi che iniziano oltre la soglia: quota con fallo\n")
print(as.data.frame(p2_oltre))
cat("\nPunto 2. Possessi oltre la soglia, per tempo trascorso dalla soglia\n")
print(as.data.frame(p2_tempo))
stopifnot(sum(p2_tempo$possessi[p2_tempo$gruppo == "tutti" & p2_tempo$definizione == "stretta"]) ==
            p2_oltre$possessi[p2_oltre$gruppo == "tutti" & p2_oltre$definizione == "stretta"])

# ---------------------------------------------------------------------
# Punto 3. Curve di probabilità di fallo (regressione logistica)
# ---------------------------------------------------------------------
# Stesso modello di 5_modelli_predittivi.R, stimato su tutti i possessi fino al primo
# fallo intenzionale del periodo compreso: la curva è la probabilità di
# INIZIARE a fare fallo in un possesso, in funzione dei secondi rimasti a
# inizio possesso, con una curva per ogni svantaggio (interazione
# tempo × svantaggio). Le altre variabili sono fissate a valori di
# riferimento: avversario in bonus, stagione 2025-26, tempi regolamentari.
# Casa/trasferta e quota pre-partita sono state tolte: nessun effetto con
# entrambe le definizioni (test del rapporto di verosimiglianza, p > 0,1).
# Il tempo entra con un termine lineare e uno al quadrato (sempre continuo,
# niente fasce né spline): per ogni svantaggio p
#   logit(prob) = a_p + b_p × t + c_p × t^2 + altre variabili.
# Il modello con il solo termine lineare non seguiva i dati (la verifica
# grafica mostrava falli sovrastimati lontano dalla fine e nessun calo negli
# ultimi 15 s): si stima ancora come confronto (p3_confronto_modelli.csv e
# grafici p3_curve_lineare_*.png per l'appendice).
# Banda al 95%: bootstrap ricampionando le PARTITE (i possessi della stessa
# partita sono dipendenti), 500 ricampionamenti, percentili 2,5 e 97,5. Per
# confronto si calcola anche la banda normale (sulla scala logit,
# fit ± 1,96 × se, poi plogis).

ALTRE <- "avversario_in_bonus + factor(stagione) + supplementare"
FORMULA <- as.formula(paste("risposta ~ (sec_inizio + I(sec_inizio^2)) * factor(svantaggio) +", ALTRE))
FORMULA_LINEARE <- as.formula(paste("risposta ~ sec_inizio * factor(svantaggio) +", ALTRE))
B_BOOTSTRAP <- 500

campioni <- list(
  stretta = tab_possessi %>% filter(!gia_fallo) %>% mutate(risposta = y),
  estesa = tab_possessi %>% filter(!gia_fallo_estesa) %>% mutate(risposta = y_estesa)
)
stopifnot(nrow(campioni$stretta) == sum(!tab_possessi$gia_fallo))

# (l'avviso "fitted probabilities numerically 0 or 1" è innocuo: viene dai
# possessi lontani dalla fine con svantaggio piccolo, dove la probabilità di
# fallo è praticamente zero)
stima <- function(d, formula = FORMULA) suppressWarnings(glm(formula, family = binomial, data = d))

griglia <- expand.grid(svantaggio = 1:9, sec_inizio = 0:120) %>%
  mutate(avversario_in_bonus = TRUE, stagione = 2026L, supplementare = FALSE)

# curva con banda normale al 95%
curva <- function(m) {
  pr <- predict(m, griglia, type = "link", se.fit = TRUE)
  griglia %>% mutate(prob = plogis(pr$fit),
                     basso = plogis(pr$fit - 1.96 * pr$se.fit),
                     alto = plogis(pr$fit + 1.96 * pr$se.fit))
}

curve <- list(); curve_lineari <- list(); adattamento <- list(); bande <- list()
prob_soglia <- list(); confronto <- list()
set.seed(2026)
for (def in names(campioni)) {
  d <- campioni[[def]]
  m <- stima(d)
  m_lin <- stima(d, FORMULA_LINEARE)
  cat("\nModello per le curve, definizione", def, ": possessi", nrow(d), ", con fallo", sum(d$risposta),
      ", convergenza", m$converged, "\n")

  cv <- curva(m)
  curve_lineari[[def]] <- curva(m_lin) %>% mutate(definizione = def)

  # banda bootstrap per partita
  partite <- unique(d$game_id)
  # probabilità a t(p), 15 s prima (più secondi rimasti) e 15 s dopo
  punti <- expand.grid(svantaggio = 1:9, scarto = c(15, 0, -15)) %>%
    mutate(sec_inizio = soglia_kenter(svantaggio) + scarto,
           avversario_in_bonus = TRUE, stagione = 2026L, supplementare = FALSE)

  righe_partita <- split(seq_len(nrow(d)), d$game_id)
  boot <- matrix(NA_real_, nrow(griglia), B_BOOTSTRAP)
  boot_punti <- matrix(NA_real_, nrow(punti), B_BOOTSTRAP)
  for (b in seq_len(B_BOOTSTRAP)) {
    scelte <- sample(partite, length(partite), replace = TRUE)
    db <- d[unlist(righe_partita[as.character(scelte)], use.names = FALSE), ]
    mb <- stima(db)
    boot[, b] <- predict(mb, griglia, type = "response")
    boot_punti[, b] <- predict(mb, punti, type = "response")
  }
  cv$basso_boot <- apply(boot, 1, quantile, 0.025, na.rm = TRUE)
  cv$alto_boot <- apply(boot, 1, quantile, 0.975, na.rm = TRUE)
  curve[[def]] <- cv %>% mutate(definizione = def)

  # con il termine al quadrato la banda bootstrap è più larga di quella
  # normale (fino a circa 1,6 volte): nei grafici e nelle probabilità alla
  # soglia si usa la banda bootstrap, più prudente
  bande[[def]] <- cv %>% group_by(svantaggio) %>%
    summarise(ampiezza_media_normale = round(100 * mean(alto - basso), 2),
              ampiezza_media_bootstrap = round(100 * mean(alto_boot - basso_boot), 2),
              rapporto = round(ampiezza_media_bootstrap / ampiezza_media_normale, 2), .groups = "drop") %>%
    mutate(definizione = def)

  prob_soglia[[def]] <- punti %>%
    transmute(definizione = def, svantaggio, soglia = round(soglia_kenter(svantaggio), 2),
              momento = factor(ifelse(scarto == 15, "15 s prima", ifelse(scarto == 0, "alla soglia", "15 s dopo")),
                               levels = c("15 s prima", "alla soglia", "15 s dopo")),
              secondi = round(sec_inizio, 2),
              prob = round(100 * predict(m, punti, type = "response"), 1),
              basso_bootstrap = round(100 * apply(boot_punti, 1, quantile, 0.025, na.rm = TRUE), 1),
              alto_bootstrap = round(100 * apply(boot_punti, 1, quantile, 0.975, na.rm = TRUE), 1),
              prob_modello_lineare = round(100 * predict(m_lin, punti, type = "response"), 1)) %>%
    arrange(svantaggio, momento)

  # adattamento: falli osservati contro attesi (somma delle probabilità
  # stimate per i possessi reali, con le loro variabili vere), per il
  # modello scelto e per quello lineare
  adattamento[[def]] <- d %>%
    mutate(attesa = fitted(m), attesa_lin = fitted(m_lin),
           fascia = cut(sec_inizio, breaks = seq(0, 120, 15), include.lowest = TRUE)) %>%
    group_by(svantaggio, fascia) %>%
    summarise(possessi = n(), osservati = sum(risposta), attesi = round(sum(attesa), 1),
              attesi_lineare = round(sum(attesa_lin), 1),
              quota_osservata = round(100 * osservati / possessi, 1),
              quota_attesa = round(100 * attesi / possessi, 1),
              quota_attesa_lineare = round(100 * attesi_lineare / possessi, 1), .groups = "drop") %>%
    mutate(definizione = def, .before = 1)

  # confronto tra i due modelli. Distanza = somma su svantaggio e fasce di
  # 15 s di (osservati - attesi)^2 / attesi, solo celle con almeno 1 fallo
  # atteso (come un chi-quadro di Pearson: più è bassa, meglio la curva
  # segue i dati). AIC = devianza + 2 × parametri (più basso = meglio).
  a <- d %>%   # come adattamento, ma senza arrotondare gli attesi
    mutate(attesa = fitted(m), attesa_lin = fitted(m_lin),
           fascia = cut(sec_inizio, breaks = seq(0, 120, 15), include.lowest = TRUE)) %>%
    group_by(svantaggio, fascia) %>%
    summarise(osservati = sum(risposta), attesi = sum(attesa), attesi_lineare = sum(attesa_lin), .groups = "drop")
  distanza <- function(oss, att) round(sum(((oss - att)^2 / att)[att >= 1]), 1)
  confronto[[def]] <- data.frame(
    definizione = def,
    modello = c("tempo lineare", "tempo + tempo al quadrato"),
    parametri = c(length(coef(m_lin)), length(coef(m))),
    devianza = round(c(deviance(m_lin), deviance(m)), 1),
    AIC = round(c(AIC(m_lin), AIC(m)), 1),
    distanza_oss_attesi = c(distanza(a$osservati, a$attesi_lineare), distanza(a$osservati, a$attesi)),
    p_test_rapporto_verosimiglianza = c(NA, signif(anova(m_lin, m, test = "LRT")[2, "Pr(>Chi)"], 3))
  )
}

p3_prob <- bind_rows(prob_soglia)
p3_adatt <- bind_rows(adattamento)
p3_bande <- bind_rows(bande)
p3_confronto <- bind_rows(confronto)
cat("\nPunto 3. Confronto tra modello lineare e con il tempo al quadrato\n")
print(p3_confronto, row.names = FALSE)
cat("\nPunto 3. Probabilità stimata di iniziare a fare fallo (%), valori di riferimento\n")
print(as.data.frame(p3_prob))
cat("\nPunto 3. Bande al 95%: ampiezza media normale e bootstrap (punti percentuali)\n")
print(as.data.frame(p3_bande))
cat("\nPunto 3. Adattamento: falli osservati e attesi\n")
print(as.data.frame(p3_adatt))
stopifnot(sum(p3_adatt$possessi[p3_adatt$definizione == "stretta"]) == nrow(campioni$stretta))

# Grafico: una curva per svantaggio, con banda, soglia e quote osservate
# (punti: quota osservata ogni 15 s, solo per il grafico; non tiene conto
# delle altre variabili, che nella curva sono fissate ai valori di riferimento)
grafico_curve <- function(def, lineare = FALSE) {
  cv <- (if (lineare) curve_lineari[[def]] else curve[[def]]) %>% mutate(pannello = etichetta_p(svantaggio))
  # banda bootstrap per il modello scelto, normale per quello lineare
  if (!lineare) cv <- cv %>% mutate(basso = basso_boot, alto = alto_boot)
  oss <- adattamento[[def]] %>%
    mutate(pannello = etichetta_p(svantaggio),
           centro = (as.numeric(fascia) - 0.5) * 15)
  soglie <- data.frame(pannello = etichetta_p(1:9), soglia = soglia_kenter(1:9))
  testo <- data.frame(pannello = etichetta_p(c(5, 8)), soglia = c(45, 90))
  ggplot(cv, aes(x = sec_inizio)) +
    geom_ribbon(aes(ymin = 100 * basso, ymax = 100 * alto), fill = "steelblue", alpha = 0.25) +
    geom_line(aes(y = 100 * prob), colour = "steelblue4", linewidth = 1) +
    geom_point(data = oss, aes(x = centro, y = quota_osservata, size = possessi), colour = "grey25") +
    geom_vline(data = soglie, aes(xintercept = soglia), colour = "firebrick", linewidth = 1) +
    geom_vline(data = testo, aes(xintercept = soglia), colour = "firebrick", linetype = "dashed") +
    facet_wrap(~ pannello, ncol = 3) +
    scale_x_reverse(breaks = seq(0, 120, 30)) +
    scale_size_area(max_size = 3.5, breaks = c(50, 200, 500)) +
    labs(title = paste0("Probabilità di iniziare a fare fallo (definizione ", def, ")",
                        if (lineare) " - modello con tempo lineare" else ""),
         subtitle = paste0("Curva e banda al 95%: regressione logistica ",
                           if (lineare) "(tempo lineare, banda normale)" else "(tempo + tempo al quadrato, banda bootstrap)",
                           ", valori di riferimento.\nPunti: quota osservata ogni 15 s. Linea rossa: soglia di Kenter",
                           " (30 s per 1-2 punti); tratteggio: 45 s e 90 s citati nel testo"),
         x = "Secondi rimasti a inizio possesso", y = "Possessi con fallo (%)", size = "Possessi") +
    tema
}
salva("p3_curve_stretta.png", grafico_curve("stretta"), larghezza = 12, altezza = 9.5)
salva("p3_curve_estesa.png", grafico_curve("estesa"), larghezza = 12, altezza = 9.5)
# per l'appendice: il modello con il solo tempo lineare
salva("p3_curve_lineare_stretta.png", grafico_curve("stretta", lineare = TRUE), larghezza = 12, altezza = 9.5)
salva("p3_curve_lineare_estesa.png", grafico_curve("estesa", lineare = TRUE), larghezza = 12, altezza = 9.5)

# ---------------------------------------------------------------------
# Punto 4. Controllo di sensibilità: 45 s per p = 5 e 90 s per p = 8
# ---------------------------------------------------------------------

pf_t <- primi_falli(soglia_testo) %>% filter(svantaggio %in% c(5, 8))
mf_t <- mai_fallo(soglia_testo) %>% filter(svantaggio %in% c(5, 8))
p4 <- pf_t %>% group_by(definizione, svantaggio) %>% riassunto_d() %>%
  select(definizione, svantaggio, soglia, primi_falli, mediana_d, prima, quota_prima, dopo, quota_dopo,
         mediana_rit_soglia, mediana_rit_occasione, quota_entro_5s_occasione) %>%
  left_join(mf_t %>% group_by(definizione, svantaggio) %>% riassunto_mai() %>%
              select(definizione, svantaggio, squadre_oltre_soglia = squadre, mai_fallo, quota_mai_fallo),
            by = c("definizione", "svantaggio")) %>%
  left_join(possessi_oltre(soglia_testo) %>% filter(svantaggio %in% c(5, 8)) %>%
              group_by(definizione, svantaggio) %>% riassunto_oltre() %>%
              select(definizione, svantaggio, possessi_oltre_soglia = possessi, quota_possessi_con_fallo = quota_con_fallo),
            by = c("definizione", "svantaggio"))
# probabilità stimata a 45 e 90 secondi, dalle curve del punto 3
p4 <- p4 %>% left_join(
  bind_rows(curve) %>%
    filter((svantaggio == 5 & sec_inizio == 45) | (svantaggio == 8 & sec_inizio == 90)) %>%
    transmute(definizione = factor(definizione, levels = c("stretta", "estesa")), svantaggio,
              prob_alla_soglia = round(100 * prob, 1)),
  by = c("definizione", "svantaggio"))
cat("\nPunto 4. Sensibilità: soglie del testo (45 s per p = 5, 90 s per p = 8)\n")
print(as.data.frame(p4))

# ---------------------------------------------------------------------
# Salvataggio
# ---------------------------------------------------------------------

write.csv(p1_margine, file.path(USCITA, "p1_primo_fallo_margine.csv"), row.names = FALSE)
write.csv(p1_stagione, file.path(USCITA, "p1_primo_fallo_stagione.csv"), row.names = FALSE)
write.csv(p2, file.path(USCITA, "p2_mai_fallo.csv"), row.names = FALSE)
write.csv(p2_oltre, file.path(USCITA, "p2_possessi_oltre_soglia.csv"), row.names = FALSE)
write.csv(p2_tempo, file.path(USCITA, "p2_tempo_dalla_soglia.csv"), row.names = FALSE)
write.csv(p3_prob, file.path(USCITA, "p3_prob_soglia.csv"), row.names = FALSE)
write.csv(p3_adatt, file.path(USCITA, "p3_adattamento.csv"), row.names = FALSE)
write.csv(p3_bande, file.path(USCITA, "p3_bande_bootstrap.csv"), row.names = FALSE)
write.csv(p3_confronto, file.path(USCITA, "p3_confronto_modelli.csv"), row.names = FALSE)
write.csv(p4, file.path(USCITA, "p4_sensibilita_testo.csv"), row.names = FALSE)
cat("\nConfronto con la soglia completato. File salvati in", normalizePath(USCITA), "\n")
