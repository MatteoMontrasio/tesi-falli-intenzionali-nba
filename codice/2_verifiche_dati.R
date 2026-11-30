# =====================================================================
# Tesi: falli intenzionali di fine partita NBA
# Verifiche sui dati prodotti da 1_preparazione_dati.R
# =====================================================================
#
# Va lanciato DOPO 1_preparazione_dati.R, nella stessa sessione di R: usa la
# tabella "pbp" con tutti gli eventi, che resta in memoria ma non viene
# salvata. Se "pbp" non c'e', rilancia prima 1_preparazione_dati.R.
#
# Cosa produce, nella cartella "dati":
#   tabella_falli_2min.csv     conteggi per categoria (svantaggio/vantaggio)
#   soglia_5s.csv              verifica della soglia dei 5 secondi: falli
#                              osservati e attesi per fascia di secondi
#                              (serve a 3_analisi_descrittiva.R)
#   controlli.csv              controlli di coerenza (possesso, bonus, conteggi)
#   riconciliazione_azioni.csv  confronto tra possessi e azioni della squadra
#                              in svantaggio (verifica della soglia dei 5 s)
#   riconciliazione_motivi.csv, riconciliazione_esempi.csv  dettaglio
#
# Pacchetti: install.packages(c("dplyr", "data.table"))
# =====================================================================

library(dplyr)

# setwd("percorso/della/cartella/codice")   # cartella che contiene questi script

if (!exists("pbp")) source("1_preparazione_dati.R", encoding = "UTF-8")

# ---------------------------------------------------------------------
# 1. Tabella dei falli per categoria (svantaggio contro vantaggio)
# ---------------------------------------------------------------------
# Falli etichettati: contati per etichetta. Personal Foul: solo quelli
# commessi dalla squadra in difesa (serve per misurare i 5 secondi).

cat_falli <- pbp %>%
  filter(period_number >= 4, sec <= FINESTRA, abs(marg_riga) >= 1, abs(marg_riga) <= MARGINE_MAX,
         intenz | (fallo_personale & in_difesa)) %>%
  mutate(sotto = marg_riga < 0,
         entro5 = sec_azione <= SECONDI_AZIONE,
         piu3_ultimi10 = marg_riga == 3 & sec < 10)

conta <- function(cond) c(svantaggio = sum(cond & cat_falli$sotto),
                          vantaggio = sum(cond & !cat_falli$sotto))
pf <- !cat_falli$intenz
tabella_falli <- rbind(
  "Falli etichettati (take foul)" = conta(cat_falli$intenz),
  "Personal Foul, totale" = conta(pf),
  "  entro 5 s dall'inizio dell'azione" = conta(pf & cat_falli$entro5),
  "  dopo 5 s" = conta(pf & !cat_falli$entro5),
  "Etichettati + Personal Foul entro 5 s" = conta(cat_falli$intenz | (pf & cat_falli$entro5)),
  "Vantaggio di 3, ultimi 10 s: take foul entro 5 s" = conta(cat_falli$intenz & cat_falli$piu3_ultimi10 & cat_falli$entro5),
  "Vantaggio di 3, ultimi 10 s: Personal Foul entro 5 s" = conta(pf & cat_falli$piu3_ultimi10 & cat_falli$entro5)
)

# possessi difensivi nella finestra, per confronto
poss_dif <- pbp %>%
  filter(period_number >= 4, !is.na(possesso)) %>%
  mutate(difensore = ifelse(possesso == home_team_id, away_team_id, home_team_id)) %>%
  group_by(game_id, pos_id) %>%
  summarise(casa = first(difensore == home_team_id), s0 = first(sec_prima), s1 = last(sec),
            mc = first(casa_prima - trasf_prima), .groups = "drop") %>%
  mutate(m = ifelse(casa, mc, -mc)) %>%
  filter(s1 <= FINESTRA, pmin(s0, FINESTRA) > 0, abs(m) >= 1, abs(m) <= MARGINE_MAX)
tabella_falli <- rbind("Possessi difensivi" = c(svantaggio = sum(poss_dif$m < 0),
                                                vantaggio = sum(poss_dif$m > 0)),
                       tabella_falli)
cat("\nFalli per categoria, ultimi 2 minuti, margine 1-9\n")
print(tabella_falli)

# ---------------------------------------------------------------------
# 2. Verifica della soglia dei 5 secondi (falli "in più")
# ---------------------------------------------------------------------
# Idea: un Personal Foul della squadra in svantaggio nei primi secondi
# dell'azione, a fine partita, è quasi sempre intenzionale. Per stimare
# quanti sono "in più" rispetto ai falli normali si confronta, secondo per
# secondo dall'inizio dell'azione, il tasso di chi è sotto negli ultimi
# 2 minuti con due riferimenti:
#   - resto della partita (tutte le azioni fuori dagli ultimi 2 minuti)
#   - squadra in vantaggio di 1-9 negli ultimi 2 minuti, escluso il
#     "foul up 3" (vantaggio di 3 con meno di 10 secondi)
# Tasso = falli nella fascia ÷ azioni ancora in corso all'inizio della
# fascia × 100 (chi fa fallo subito ha poche azioni che arrivano a 6 s:
# contando tutte le azioni i tassi delle fasce lunghe sarebbero sottostimati).
# Un'azione inizia con il possesso o riprende dopo un fallo di squadra; si
# escludono le azioni senza gioco (solo tiri liberi, cambi, time-out).
# Le fasce sono chiuse a destra: 0-1 va da 0 a 1 s compreso, 1-2 da oltre
# 1 a 2 s compreso, ecc.; "in corso" a inizio fascia = durata > a.
# I falli si contano evento per evento con gli stessi criteri della tabella
# per categoria (margine letto sulla riga del fallo): così la somma delle
# prime cinque fasce coincide con i Personal Foul "entro 5 s".

non_vivo <- pbp$is_ft | pbp$type_text %in% c("Substitution", "Jumpball", "Jump Ball",
                                             "End Period", "End Game") |
  grepl("Timeout|Review|Challenge|Technical|Ejection|Delay|Not Available|No Turnover|No Foul|No Violation",
        pbp$type_text)

# (data.table qui solo per velocità: sono circa un milione di azioni)
az_dt <- data.table::as.data.table(
  pbp %>%
    mutate(vivo = !non_vivo,
           t_pf = ifelse(fallo_personale & in_difesa, sec_azione, Inf),
           inizio_az = pmin(inizio_pos, coalesce(ultimo_stop, Inf)),
           casa_att = possesso == home_team_id,
           mc = casa_prima - trasf_prima) %>%
    filter(!is.na(possesso)) %>%
    select(game_id, pos_id, period_number, sec, fallo_squadra, vivo, t_pf, inizio_az, casa_att, mc)
)
az_dt[, n_az := cumsum(data.table::shift(fallo_squadra, fill = FALSE)), by = .(game_id, pos_id)]
az_dt <- az_dt[, .(per = period_number[1], inizio = inizio_az[1], fine = sec[.N],
                   casa_att = casa_att[1], mc = mc[1], vivo = any(vivo), t_pf = min(t_pf)),
               by = .(game_id, pos_id, n_az)]
azioni <- as.data.frame(az_dt) %>%
  mutate(m_dif = ifelse(casa_att, -mc, mc),            # margine della difesa
         durata = inizio - fine,
         finale = per >= 4 & inizio <= FINESTRA) %>%
  filter(vivo, durata >= 0)

gr_sotto <- azioni %>% filter(finale, m_dif <= -1, m_dif >= -MARGINE_MAX)
gr_resto <- azioni %>% filter(!finale)
gr_sopra <- azioni %>% filter(finale, m_dif >= 1, m_dif <= MARGINE_MAX, !(m_dif == 3 & inizio < 10))

# Riconciliazione tra possessi (tab_possessi, 13.156) e azioni (gr_sotto):
# azioni = possessi - possessi senza azioni contate
#          + azioni in più nei possessi del campione (ripresa dopo un fallo)
#          + azioni contate fuori dai possessi del campione
chiave <- readRDS("dati/tab_possessi.rds") %>%
  distinct(game_id, pos_id) %>%
  mutate(game_id = as.character(game_id), campione = TRUE)

ric <- as.data.frame(az_dt) %>%
  mutate(game_id = as.character(game_id),
         m_dif = ifelse(casa_att, -mc, mc),
         durata = inizio - fine,
         conta = per >= 4 & inizio <= FINESTRA & m_dif <= -1 &
                 m_dif >= -MARGINE_MAX & vivo & durata >= 0) %>%
  left_join(chiave, by = c("game_id", "pos_id")) %>%
  mutate(campione = coalesce(campione, FALSE))

per_possesso <- ric %>% filter(campione) %>%
  group_by(game_id, pos_id) %>%
  summarise(n_conta = sum(conta), n_vive = sum(vivo), .groups = "drop")

riconciliazione <- data.frame(
  voce = c("possessi del campione",
           "meno: possessi senza gioco vivo",
           "meno: possessi con gioco ma nessuna azione contata",
           "più: azioni in più (ripresa dopo un fallo)",
           "più: azioni contate fuori dai possessi del campione",
           "azioni della squadra in svantaggio (gr_sotto)"),
  n = c(nrow(chiave),
        -(sum(per_possesso$n_conta == 0 & per_possesso$n_vive == 0) +
            nrow(chiave) - nrow(per_possesso)),
        -sum(per_possesso$n_conta == 0 & per_possesso$n_vive > 0),
        sum(pmax(per_possesso$n_conta - 1, 0)),
        sum(ric$conta & !ric$campione),
        nrow(gr_sotto)))
cat("\nRiconciliazione tra possessi e azioni della squadra in svantaggio:\n")
print(riconciliazione)
stopifnot(sum(riconciliazione$n[1:5]) == riconciliazione$n[6])
write.csv(riconciliazione, "dati/riconciliazione_azioni.csv", row.names = FALSE)

# Possessi con gioco ma nessuna azione contata: per quale motivo le loro
# azioni con gioco vivo restano fuori? (un'azione può avere più motivi)
senza_conta <- per_possesso %>% filter(n_conta == 0, n_vive > 0) %>% select(game_id, pos_id)
motivi <- ric %>% semi_join(senza_conta, by = c("game_id", "pos_id")) %>% filter(vivo) %>%
  summarise(azioni = n(),
            periodo_prima_del_4 = sum(per < 4),
            inizio_oltre_finestra = sum(inizio > FINESTRA),
            margine_fuori_1_9 = sum(m_dif > -1 | m_dif < -MARGINE_MAX),
            durata_negativa = sum(durata < 0, na.rm = TRUE),
            durata_mancante = sum(is.na(durata)))
cat("\nMotivi di esclusione delle azioni nei possessi senza azioni contate:\n")
print(motivi)
esempi <- ric %>% semi_join(senza_conta, by = c("game_id", "pos_id")) %>% filter(vivo) %>%
  select(game_id, pos_id, n_az, per, inizio, fine, durata, m_dif) %>% head(15)
print(esempi)
write.csv(motivi, "dati/riconciliazione_motivi.csv", row.names = FALSE)
write.csv(esempi, "dati/riconciliazione_esempi.csv", row.names = FALSE)
rm(chiave, ric, per_possesso, senza_conta, motivi, esempi)

# Personal Foul della difesa, evento per evento
pf_dif <- pbp %>% filter(fallo_personale, in_difesa)
in_finestra <- pf_dif$period_number >= 4 & pf_dif$sec <= FINESTRA
t_sotto <- pf_dif$sec_azione[in_finestra & pf_dif$marg_riga <= -1 & pf_dif$marg_riga >= -MARGINE_MAX]
t_sopra <- pf_dif$sec_azione[in_finestra & pf_dif$marg_riga >= 1 & pf_dif$marg_riga <= MARGINE_MAX &
                               !(pf_dif$marg_riga == 3 & pf_dif$sec < 10)]
t_resto <- pf_dif$sec_azione[!in_finestra]

FASCE <- c(0:10, 15, 24)
in_fascia <- function(x, a, b) if (a == 0) x >= 0 & x <= b else x > a & x <= b
tassi <- function(g, t_falli) {
  t(sapply(seq_len(length(FASCE) - 1), function(i) {
    a <- FASCE[i]; b <- FASCE[i + 1]
    in_corso <- if (a == 0) nrow(g) else sum(g$durata > a)
    falli <- sum(in_fascia(t_falli, a, b), na.rm = TRUE)
    c(in_corso = in_corso, falli = falli, x100 = 100 * falli / in_corso)
  }))
}
ts <- tassi(gr_sotto, t_sotto); tr <- tassi(gr_resto, t_resto); to <- tassi(gr_sopra, t_sopra)
soglia_5s <- data.frame(
  fascia = paste0(head(FASCE, -1), "-", FASCE[-1], " s"),
  azioni_in_corso = ts[, "in_corso"], falli_osservati = ts[, "falli"],
  azioni_resto = tr[, "in_corso"], falli_resto = tr[, "falli"],
  azioni_sopra = to[, "in_corso"], falli_sopra = to[, "falli"],
  tasso_sotto = round(ts[, "x100"], 3), tasso_resto = round(tr[, "x100"], 3),
  tasso_sopra = round(to[, "x100"], 3),
  attesi_resto = round(ts[, "in_corso"] * tr[, "x100"] / 100, 1),
  attesi_sopra = round(ts[, "in_corso"] * to[, "x100"] / 100, 1)
)
soglia_5s$eccesso_resto <- soglia_5s$falli_osservati - soglia_5s$attesi_resto
soglia_5s$quota_intenz_resto <- round(100 * soglia_5s$eccesso_resto / soglia_5s$falli_osservati, 1)
soglia_5s$quota_intenz_sopra <- round(100 * (soglia_5s$falli_osservati - soglia_5s$attesi_sopra) /
                                        soglia_5s$falli_osservati, 1)
cat("\nVerifica della soglia dei 5 secondi\n")
print(soglia_5s, row.names = FALSE)

# ---------------------------------------------------------------------
# 3. Controlli di coerenza
# ---------------------------------------------------------------------

tardi <- pbp %>% filter(period_number >= 4, sec <= FINESTRA)
quota <- function(cond) round(100 * mean(cond, na.rm = TRUE), 1)

take <- pbp %>% filter(type_text == "Personal Take Foul")

controlli <- data.frame(
  controllo = c(
    "eventi negli ultimi 2 minuti senza possesso (%)",
    "tiri tentati dalla squadra in possesso (%)",
    "palle perse dalla squadra in possesso (%)",
    "falli intenzionali commessi dalla squadra in difesa (%)",
    "Personal Take Foul: bonus calcolato = liberi tirati (%)",
    "falli etichettati in tab_falli (stretta)",
    "falli in tab_falli (estesa)",
    "partite con quota (game_spread_available) (%)",
    "possessi in tab_possessi",
    "possessi con y = 1, stretta (%)",
    "possessi con y = 1, estesa (%)",
    "possessi con avversario in bonus (%)"
  ),
  valore = c(
    quota(is.na(tardi$possesso)),
    quota(tardi$possesso[tardi$tiro] == tardi$team_id[tardi$tiro]),
    quota(tardi$possesso[tardi$persa] == tardi$team_id[tardi$persa]),
    quota(tardi$possesso[tardi$intenz] != tardi$team_id[tardi$intenz]),
    quota(ifelse(take$squadra_casa, take$casa_concede_liberi, take$trasf_concede_liberi) ==
            (take$ft_tentati > 0)),
    sum(tab_falli$stretta),
    nrow(tab_falli),
    quota(tapply(as.logical(pbp$game_spread_available), pbp$game_id, any)),
    nrow(tab_possessi),
    quota(tab_possessi$y == 1),
    quota(tab_possessi$y_estesa == 1),
    quota(tab_possessi$avversario_in_bonus)
  )
)
print(controlli, right = FALSE)

cat("\nPersonal Take Foul: bonus calcolato (righe) contro liberi tirati (colonne)\n")
print(table(bonus = ifelse(take$squadra_casa, take$casa_concede_liberi, take$trasf_concede_liberi),
            liberi = take$ft_tentati > 0))

cat("\nPossessi e falli per stagione\n")
print(tab_possessi %>% group_by(stagione) %>%
        summarise(possessi = n(), y1 = sum(y), quota_y1 = round(100 * mean(y), 1),
                  y1_estesa = sum(y_estesa), quota_y1_estesa = round(100 * mean(y_estesa), 1)))

# ---------------------------------------------------------------------
# 4. Salvataggio
# ---------------------------------------------------------------------

write.csv(data.frame(categoria = rownames(tabella_falli), tabella_falli, row.names = NULL),
          file.path(CARTELLA, "tabella_falli_2min.csv"), row.names = FALSE)
write.csv(soglia_5s, file.path(CARTELLA, "soglia_5s.csv"), row.names = FALSE)
write.csv(controlli, file.path(CARTELLA, "controlli.csv"), row.names = FALSE)

cat("\nVerifiche completate. File salvati in", normalizePath(CARTELLA), "\n")
