# =====================================================================
# Tesi: falli intenzionali di fine partita NBA
# Preparazione dei dati: download, pulizia, possesso e definizioni di fallo
# =====================================================================
#
# FINESTRA UNICA DELLA TESI: ULTIMI 2 MINUTI del 4° quarto e di ogni
# supplementare. Tutti i conteggi e tutte le tabelle usano solo questa
# finestra (costante FINESTRA qui sotto).
#
# PRIMO FALLO PER PERIODO: il primo fallo intenzionale (primo_fallo_*) e
# il "fallo già fatto" (gia_fallo*) si contano per partita, squadra e
# periodo. I falli di squadra ripartono da zero in ogni supplementare
# (regola NBA 12B, sezione V), quindi ogni finale di periodo è un caso a sé.
#
# Due definizioni di fallo intenzionale:
#   stretta  = falli etichettati Personal Take Foul. Away from Play Foul e
#              Transition Take Foul sono esclusi: la penalita' e' diversa
#              (un libero e possesso all'attacco), quindi sono un'altra scelta
#              rispetto al fallo che manda ai liberi o a una rimessa
#   estesa   = stretta + Personal Foul commessi dalla squadra in svantaggio,
#              in difesa, entro 5 secondi dall'inizio dell'azione (inizio del
#              possesso o rimessa dopo un fallo precedente)
#
# Cosa produce, nella cartella "dati":
#   tab_falli.rds              una riga per fallo intenzionale (definizione
#                              estesa; colonna "stretta" = TRUE per i falli
#                              etichettati) della squadra sotto di 1-9 punti:
#                              fasi 2, 3 e 5
#   tab_possessi.rds           una riga per possesso dell'avversario, con la
#                              squadra in difesa sotto di 1-9 punti; risposte
#                              y (stretta) e y_estesa: 5_modelli_predittivi.R
#   pbp_finali.rds             tutti gli eventi della finestra, con il
#                              possesso ricostruito: 3_analisi_descrittiva.R
#   versione_dati.csv          data di download e firma md5 dei file usati
#   scarti.csv                 righe e partite scartate, con il motivo
#
# Le verifiche (tabella dei falli per categoria, soglia dei 5 secondi,
# controlli di coerenza, campione per la validazione a mano) sono nello
# script "2_verifiche_dati.R", che va lanciato dopo questo.
#
# Pacchetti necessari (una volta sola):
#   install.packages(c("arrow", "dplyr"))
#
# Lo script si esegue dall'inizio alla fine. Se i conteggi dei falli
# etichettati non tornano con 605, 562, 507 e 456 si ferma con un errore.
# =====================================================================

library(dplyr)

# setwd("percorso/della/cartella/codice")   # cartella che contiene questi script

options(timeout = 600)   # i file pesano circa 20 MB l'uno

# ---------------------------------------------------------------------
# 0. Impostazioni
# ---------------------------------------------------------------------

CARTELLA <- "dati"
STAGIONI <- 2023:2026    # anno in cui finisce la stagione: 2026 = 2025-26
URL_BASE <- "https://raw.githubusercontent.com/sportsdataverse/hoopR-nba-data/main/nba/pbp/parquet"

# Falli intenzionali: solo i Personal Take Foul (vedi l'intestazione)
FALLI_INTENZ <- c("Personal Take Foul")

# Falli che contano come falli di squadra (regola NBA 12B, sezione V):
# i falli offensivi e i doppi falli NON contano, i tecnici neppure.
FALLI_SQUADRA <- c("Shooting Foul", "Personal Foul", "Loose Ball Foul",
                   "Personal Take Foul", "Transition Take Foul",
                   "Away from Play Foul", "Clear Path Foul",
                   "Flagrant Foul Type 1", "Flagrant Foul Type 2")

# Falli che commette solo la squadra in difesa (servono a capire chi
# attacca quando il possesso non è ancora noto, per esempio a inizio quarto)
FALLI_DIFENSIVI <- c("Shooting Foul", "Personal Foul", "Personal Take Foul",
                     "Transition Take Foul", "Away from Play Foul",
                     "Clear Path Foul")

FINESTRA <- 120          # ultimi 2 minuti: unica finestra della tesi
SECONDI_AZIONE <- 5      # soglia per i Personal Foul della definizione estesa
MARGINE_MAX <- 9         # margine considerato: squadra sotto (o sopra) di 1-9 punti,
                         # cioè di uno, due o tre possessi

# Falli etichettati come intenzionali della squadra sotto di 1-9 punti
# negli ultimi 2 minuti (verificati anche con un calcolo indipendente)
CONTEGGI_ATTESI <- c(`2023` = 605, `2024` = 562, `2025` = 507, `2026` = 456)

COLONNE <- c("game_id", "game_play_number", "sequence_number", "type_text",
             "text", "period_number", "clock_minutes", "clock_seconds",
             "home_score", "away_score", "team_id", "home_team_id",
             "away_team_id", "home_team_abbrev", "away_team_abbrev",
             "shooting_play", "scoring_play", "season", "season_type",
             "home_team_spread", "game_spread_available", "game_date")

# Riempie i valori mancanti con l'ultimo valore non mancante precedente
riempi_avanti <- function(x) {
  i <- ifelse(is.na(x), 0L, seq_along(x))
  i <- cummax(i)
  x[ifelse(i == 0L, NA, i)]
}

# ---------------------------------------------------------------------
# 1. Download e lettura
# ---------------------------------------------------------------------

dir.create(CARTELLA, showWarnings = FALSE)

leggi_stagione <- function(anno) {
  file <- file.path(CARTELLA, sprintf("play_by_play_%d.parquet", anno))
  if (!file.exists(file)) {
    message("Scarico la stagione ", anno - 1, "-", anno %% 100, " ...")
    download.file(sprintf("%s/play_by_play_%d.parquet", URL_BASE, anno),
                  file, mode = "wb")
  }
  as.data.frame(arrow::read_parquet(file, col_select = COLONNE))
}

pbp <- bind_rows(lapply(STAGIONI, leggi_stagione)) %>%
  filter(season_type == 2)               # solo regular season

# Versione dei dati: hoopR a volte rielabora i file (per esempio corregge
# punteggi), quindi una volta scaricati i file NON vanno riscaricati.
# La "firma" md5 identifica esattamente la versione usata: va riportata
# nella tesi insieme alla data di download.
file_dati <- file.path(CARTELLA, sprintf("play_by_play_%d.parquet", STAGIONI))
versione_dati <- data.frame(file = basename(file_dati),
                            scaricato_il = format(file.info(file_dati)$mtime, "%Y-%m-%d"),
                            md5 = unname(tools::md5sum(file_dati)))
cat("\nVersione dei dati usata\n")
print(versione_dati, row.names = FALSE)

# ---------------------------------------------------------------------
# 2. Controlli di qualità (ogni scarto viene annotato)
# ---------------------------------------------------------------------

scarti <- data.frame(motivo = character(), righe = integer(), partite = integer())
annota <- function(motivo, righe, partite = NA_integer_) {
  scarti <<- rbind(scarti, data.frame(motivo = motivo, righe = righe, partite = partite))
}

annota("righe di partenza (regular season)", nrow(pbp), n_distinct(pbp$game_id))

# a) eventi duplicati (stessa partita, stesso numero, stesso testo e tempo)
dup <- duplicated(pbp[, c("game_id", "sequence_number", "type_text", "text",
                          "period_number", "clock_minutes", "clock_seconds")])
annota("eventi duplicati", sum(dup))
pbp <- pbp[!dup, ]

# b) righe senza tempo, quarto o punteggio
senza <- is.na(pbp$clock_minutes) | is.na(pbp$clock_seconds) |
  is.na(pbp$period_number) | is.na(pbp$home_score) | is.na(pbp$away_score)
annota("righe senza tempo, quarto o punteggio", sum(senza))
pbp <- pbp[!senza, ]

# c) partite con meno di 4 quarti
quarti <- tapply(pbp$period_number, pbp$game_id, max)
corte <- as.numeric(names(quarti)[quarti < 4])
annota("partite con meno di 4 quarti", sum(pbp$game_id %in% corte), length(corte))
pbp <- pbp[!pbp$game_id %in% corte, ]

annota("righe rimaste", nrow(pbp), n_distinct(pbp$game_id))

# ---------------------------------------------------------------------
# 3. Variabili di base per ogni evento
# ---------------------------------------------------------------------

pbp <- pbp %>%
  mutate(sec = clock_minutes * 60 + clock_seconds) %>%    # secondi rimasti nel periodo
  # ordine cronologico: in alcune partite sequence_number non segue il
  # tempo, quindi si ordina per quarto, secondi rimasti e numero d'azione
  arrange(game_id, period_number, desc(sec), game_play_number) %>%
  mutate(
    riga = row_number(),
    durata_periodo = ifelse(period_number <= 4, 720, 300),
    squadra_casa = coalesce(team_id == home_team_id, FALSE),
    squadra_trasf = coalesce(team_id == away_team_id, FALSE),
    avversario = ifelse(squadra_casa, away_team_id,
                        ifelse(squadra_trasf, home_team_id, NA)),
    shooting_play = coalesce(as.logical(shooting_play), FALSE),
    scoring_play = coalesce(as.logical(scoring_play), FALSE),
    
    # tiri liberi: "Free Throw - 1 of 2", "Free Throw - Flagrant 2 of 2", ...
    is_ft = startsWith(type_text, "Free Throw"),
    ft_tecnico = is_ft & grepl("Technical", type_text),
    ft_ultimo = is_ft & !ft_tecnico & grepl("(\\d) of \\1$", type_text, perl = TRUE),
    ft_segnato = is_ft & scoring_play,
    
    tiro = shooting_play & !is_ft,
    tiro_segnato = tiro & scoring_play,
    persa = (grepl("Turnover", type_text) & type_text != "No Turnover") |
      type_text == "Traveling",
    rimb_dif = type_text == "Defensive Rebound",
    rimb_off = type_text == "Offensive Rebound",
    palla_contesa = type_text %in% c("Jumpball", "Jump Ball"),
    
    fallo_squadra = type_text %in% FALLI_SQUADRA,
    fallo_dif = type_text %in% FALLI_DIFENSIVI,
    intenz = type_text %in% FALLI_INTENZ,
    fallo_personale = type_text == "Personal Foul"
  )

# ---------------------------------------------------------------------
# 4. Punteggio prima dell'evento e risultato finale
# ---------------------------------------------------------------------

pbp <- pbp %>%
  group_by(game_id) %>%
  mutate(
    casa_prima = lag(home_score, default = 0),
    trasf_prima = lag(away_score, default = 0),
    finale_casa = max(home_score),
    finale_trasf = max(away_score)
  ) %>%
  group_by(game_id, period_number) %>%
  mutate(sec_prima = lag(sec, default = first(durata_periodo))) %>%
  ungroup() %>%
  mutate(
    vince_casa = finale_casa > finale_trasf,
    # margine dal punto di vista di chi compie l'evento (negativo = sotto)
    marg_prima = ifelse(squadra_casa, casa_prima - trasf_prima,
                        ifelse(squadra_trasf, trasf_prima - casa_prima, NA)),
    # margine letto sulla riga stessa: per i falli è la definizione del
    # piano (il fallo non cambia il punteggio) e dà i conteggi 605, 562, 507, 456
    marg_riga = ifelse(squadra_casa, home_score - away_score,
                       ifelse(squadra_trasf, away_score - home_score, NA))
  )

# ---------------------------------------------------------------------
# 5. Ricostruzione del possesso
# ---------------------------------------------------------------------
# Per ogni evento che passa (o assegna) la palla si scrive chi la ha DOPO:
#   canestro segnato             -> avversario di chi ha tirato
#   ultimo libero segnato        -> avversario di chi ha tirato
#   ultimo libero con possesso
#   mantenuto (flagrant, clear
#   path, 1 libero dopo transition
#   take o away from play)       -> chi ha tirato, segnato o no
#   rimbalzo difensivo           -> chi prende il rimbalzo
#   palla persa                  -> avversario di chi la perde
#   palla contesa, inizio quarto -> sconosciuto (-1), si deduce dopo
# Il rimbalzo offensivo, i time-out e i falli non cambiano possesso.

pbp <- pbp %>%
  group_by(game_id) %>%
  mutate(ultimo_fallo = riempi_avanti(ifelse(fallo_squadra, type_text, NA))) %>%
  ungroup() %>%
  mutate(
    ft_mantiene = ft_ultimo & (
      grepl("Flagrant|Clear Path", type_text) |
        (type_text == "Free Throw - 1 of 1" &
           coalesce(ultimo_fallo %in% c("Transition Take Foul", "Away from Play Foul"), FALSE))),
    palla_dopo = case_when(
      tiro_segnato ~ avversario,
      ft_mantiene ~ team_id,
      ft_ultimo & ft_segnato ~ avversario,
      rimb_dif ~ team_id,
      persa ~ avversario,
      palla_contesa ~ -1,
      TRUE ~ NA_real_
    ),
    # chi attacca, quando l'evento lo rivela
    segnale_attacco = case_when(
      tiro | (is_ft & !ft_tecnico) | persa | rimb_off ~ as.numeric(team_id),
      fallo_dif ~ as.numeric(avversario),
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(game_id, period_number) %>%
  mutate(
    palla_cum = riempi_avanti(palla_dopo),
    possesso_grezzo = coalesce(lag(palla_cum), -1),   # chi ha la palla durante l'evento
    tratto = cumsum(possesso_grezzo != lag(possesso_grezzo, default = -999))
  ) %>%
  ungroup()

# Tratti con possesso sconosciuto: si prende la prima squadra che attacca
ignoti <- pbp %>%
  filter(possesso_grezzo == -1) %>%
  group_by(game_id, period_number, tratto) %>%
  summarise(dedotto = segnale_attacco[!is.na(segnale_attacco)][1], .groups = "drop")

pbp <- pbp %>%
  left_join(ignoti, by = c("game_id", "period_number", "tratto")) %>%
  mutate(possesso = ifelse(possesso_grezzo == -1, dedotto, possesso_grezzo)) %>%
  select(-dedotto) %>%
  group_by(game_id) %>%
  mutate(
    cambio = is.na(possesso) |
      coalesce(possesso != lag(possesso), TRUE) |
      coalesce(period_number != lag(period_number), TRUE),
    pos_id = cumsum(cambio)
  ) %>%
  ungroup()

# ---------------------------------------------------------------------
# 6. Falli di squadra e bonus
# ---------------------------------------------------------------------
# Regola NBA: si va in bonus al 5° fallo di squadra del quarto (4° nei
# supplementari). Se una squadra non ha raggiunto il limite, negli ultimi
# 2 minuti del periodo ha diritto a un solo fallo senza tiri liberi.
# Quindi, PRIMA di un nuovo fallo, la squadra concede liberi se:
#   falli nel periodo >= limite  OPPURE  falli negli ultimi 2 minuti >= 1

pbp <- pbp %>%
  mutate(
    fs_casa = fallo_squadra & squadra_casa,
    fs_trasf = fallo_squadra & squadra_trasf,
    limite = ifelse(period_number <= 4, 4, 3)
  ) %>%
  group_by(game_id, period_number) %>%
  mutate(
    falli_casa_prima = cumsum(fs_casa) - fs_casa,
    falli_trasf_prima = cumsum(fs_trasf) - fs_trasf,
    falli_casa_ult2_prima = cumsum(fs_casa & sec <= 120) - (fs_casa & sec <= 120),
    falli_trasf_ult2_prima = cumsum(fs_trasf & sec <= 120) - (fs_trasf & sec <= 120)
  ) %>%
  ungroup() %>%
  mutate(
    casa_concede_liberi = falli_casa_prima >= limite | falli_casa_ult2_prima >= 1,
    trasf_concede_liberi = falli_trasf_prima >= limite | falli_trasf_ult2_prima >= 1
  )

# ---------------------------------------------------------------------
# 7. Tiri liberi collegati a ogni fallo
# ---------------------------------------------------------------------
# Ogni tiro libero (non tecnico) viene attribuito all'ultimo fallo di
# squadra commesso dall'avversario di chi tira.

pbp <- pbp %>%
  group_by(game_id) %>%
  mutate(
    ult_fallo_casa = riempi_avanti(ifelse(fs_casa, riga, NA)),
    ult_fallo_trasf = riempi_avanti(ifelse(fs_trasf, riga, NA))
  ) %>%
  ungroup() %>%
  mutate(fallo_rif = case_when(
    is_ft & !ft_tecnico & squadra_trasf ~ ult_fallo_casa,
    is_ft & !ft_tecnico & squadra_casa ~ ult_fallo_trasf,
    TRUE ~ NA_integer_
  ))

liberi <- pbp %>%
  filter(!is.na(fallo_rif)) %>%
  group_by(fallo_rif) %>%
  summarise(ft_tentati = n(), ft_segnati = sum(ft_segnato), .groups = "drop")

pbp <- pbp %>%
  left_join(liberi, by = c("riga" = "fallo_rif")) %>%
  mutate(ft_tentati = coalesce(ft_tentati, 0L),
         ft_segnati = coalesce(ft_segnati, 0L))

# ---------------------------------------------------------------------
# 7b. Secondi dall'inizio dell'azione e definizione estesa
# ---------------------------------------------------------------------
# L'azione inizia con il possesso oppure riparte dalla rimessa dopo un
# fallo di squadra precedente nello stesso possesso.

# (calcolo vettoriale: con group_by sarebbe molto lento, ci sono circa un
# milione di possessi)
pbp <- pbp %>% arrange(riga)
n <- nrow(pbp)
stesso_pos <- function(i) !is.na(i) & pbp$game_id[pmax(i, 1)] == pbp$game_id &
  pbp$pos_id[pmax(i, 1)] == pbp$pos_id
primo <- c(TRUE, pbp$game_id[-1] != pbp$game_id[-n] | pbp$pos_id[-1] != pbp$pos_id[-n])
i_primo <- riempi_avanti(ifelse(primo, seq_len(n), NA))                  # prima riga del possesso
i_fallo <- c(NA, riempi_avanti(ifelse(pbp$fallo_squadra, seq_len(n), NA))[-n])  # ultimo fallo prima
pbp <- pbp %>%
  mutate(
    inizio_pos = sec_prima[i_primo],
    ultimo_stop = ifelse(stesso_pos(i_fallo), sec[pmax(i_fallo, 1)], NA),
    # arrotondato a 0,1 s (precisione del cronometro): evita errori di
    # arrotondamento del computer, per esempio 5,00000000000000178 invece di 5
    sec_azione = round(pmin(inizio_pos, coalesce(ultimo_stop, Inf)) - sec, 1),
    in_difesa = coalesce(team_id != possesso, FALSE),
    pf_entro5 = fallo_personale & in_difesa & sec_azione <= SECONDI_AZIONE,
    # definizione estesa: etichetta OPPURE Personal Foul entro 5 s della
    # squadra in svantaggio (la condizione sullo svantaggio è applicata
    # nei filtri qui sotto)
    intenz_estesa = intenz | pf_entro5
  )

# ---------------------------------------------------------------------
# 8. Tabella dei falli intenzionali (fasi 2, 3, 5) - SOLO ULTIMI 2 MINUTI
# ---------------------------------------------------------------------

tab_falli <- pbp %>%
  filter(intenz_estesa, period_number >= 4, sec <= FINESTRA,
         marg_riga <= -1, marg_riga >= -MARGINE_MAX) %>%
  transmute(
    stagione = season,
    game_id, sequence_number,
    data = game_date,
    periodo = period_number,
    supplementare = period_number > 4,
    secondi = sec,
    svantaggio = -marg_riga,                        # p nella formula di Kenter
    squadra = team_id, avversario,
    casa = squadra_casa,
    tipo_fallo = type_text,
    stretta = intenz,                               # TRUE = fallo etichettato
    sec_azione,
    falli_squadra_prima = ifelse(squadra_casa, falli_casa_prima, falli_trasf_prima),
    avversario_in_bonus = ifelse(squadra_casa, casa_concede_liberi, trasf_concede_liberi),
    palla_avversario = coalesce(possesso == avversario, FALSE),
    ft_tentati, ft_segnati,
    esito_liberi = ifelse(ft_tentati == 0, "nessun libero", as.character(ft_segnati)),
    favorito_punti = ifelse(squadra_casa, home_team_spread, -home_team_spread),
    vittoria = ifelse(squadra_casa, vince_casa, !vince_casa)
  ) %>%
  group_by(game_id, squadra, periodo) %>%      # primo fallo del PERIODO
  mutate(
    primo_fallo_estesa = row_number() == 1,                       # per 4_confronto_soglia_kenter.R
    primo_fallo_stretta = stretta & cumsum(stretta) == 1
  ) %>%
  ungroup()

# Test della preparazione dei dati: i conteggi dei falli etichettati devono tornare
conteggi <- table(tab_falli$stagione[tab_falli$stretta])
cat("\nFalli intenzionali, ultimi 2 minuti, squadra sotto di 1-9 punti\n")
print(rbind(stretta = table(tab_falli$stagione[tab_falli$stretta]),
            estesa = table(tab_falli$stagione)))
if (!identical(as.numeric(conteggi[names(CONTEGGI_ATTESI)]), as.numeric(CONTEGGI_ATTESI))) {
  stop("I conteggi dei falli etichettati non tornano con 605, 562, 507, 456: ",
       "controllare il codice prima di andare avanti.")
}

# ---------------------------------------------------------------------
# 9. Tabella dei possessi (modelli predittivi) - SOLO ULTIMI 2 MINUTI
# ---------------------------------------------------------------------
# Unità: possesso della squadra in vantaggio di 1-9 punti (la difesa è
# sotto di 1-9). Il possesso in corso a 2:00 entra con inizio troncato a
# 120 secondi.
# y        = 1 se la difesa commette almeno un fallo etichettato (stretta)
# y_estesa = 1 se commette un fallo etichettato o un Personal Foul entro 5 s

tab_possessi <- pbp %>%
  filter(period_number >= 4, !is.na(possesso)) %>%
  mutate(
    difensore = ifelse(possesso == home_team_id, away_team_id, home_team_id),
    dif_casa = difensore == home_team_id,
    del_dif = coalesce(team_id == difensore, FALSE),
    intenz_dif = intenz & del_dif,
    estesa_dif = intenz_estesa & del_dif,
    personale_dif = fallo_personale & del_dif
  ) %>%
  group_by(game_id, pos_id) %>%
  summarise(
    stagione = first(season),
    periodo = first(period_number),
    attaccante = first(possesso),
    difensore = first(difensore),
    casa = first(dif_casa),
    sec_inizio_vero = first(sec_prima),
    sec_fine = last(sec),
    marg_casa = first(casa_prima - trasf_prima),
    falli_dif_prima = ifelse(first(dif_casa), first(falli_casa_prima), first(falli_trasf_prima)),
    falli_att_prima = ifelse(first(dif_casa), first(falli_trasf_prima), first(falli_casa_prima)),
    avversario_in_bonus = ifelse(first(dif_casa), first(casa_concede_liberi), first(trasf_concede_liberi)),
    n_intenz = sum(intenz_dif),
    n_estesa = sum(estesa_dif),
    fallo_personale = any(personale_dif),
    favorito_punti = ifelse(first(dif_casa), first(home_team_spread), -first(home_team_spread)),
    vittoria = ifelse(first(dif_casa), first(vince_casa), !first(vince_casa)),
    .groups = "drop"
  ) %>%
  mutate(
    sec_inizio = pmin(sec_inizio_vero, FINESTRA),
    svantaggio = ifelse(casa, -marg_casa, marg_casa),   # punti sotto della difesa
    supplementare = periodo > 4,
    y = as.integer(n_intenz > 0),
    y_estesa = as.integer(n_estesa > 0)
  ) %>%
  filter(sec_fine <= FINESTRA, sec_inizio > 0, svantaggio >= 1, svantaggio <= MARGINE_MAX) %>%
  arrange(game_id, pos_id) %>%
  group_by(game_id, periodo, difensore) %>%    # si riparte da capo in ogni periodo
  mutate(gia_fallo = lag(cumsum(y) > 0, default = FALSE),            # fallo già fatto prima nel periodo?
         gia_fallo_estesa = lag(cumsum(y_estesa) > 0, default = FALSE)) %>%
  ungroup() %>%
  select(stagione, game_id, pos_id, periodo, supplementare, sec_inizio, sec_inizio_vero, sec_fine,
         svantaggio, difensore, attaccante, casa, favorito_punti, falli_dif_prima,
         falli_att_prima, avversario_in_bonus, gia_fallo, gia_fallo_estesa,
         fallo_personale, n_intenz, n_estesa, y, y_estesa, vittoria)

# ---------------------------------------------------------------------
# 10. Salvataggio
# ---------------------------------------------------------------------

pbp_finali <- pbp %>%
  filter(period_number >= 4, sec <= FINESTRA) %>%
  select(season, game_id, sequence_number, period_number, sec, type_text, text,
         team_id, avversario, home_team_id, away_team_id, home_score, away_score,
         marg_prima, marg_riga, possesso, pos_id, sec_azione, intenz, intenz_estesa,
         fallo_personale, fallo_squadra, casa_concede_liberi, trasf_concede_liberi,
         ft_tentati, ft_segnati, home_team_spread, vince_casa)

saveRDS(tab_falli, file.path(CARTELLA, "tab_falli.rds"))
saveRDS(tab_possessi, file.path(CARTELLA, "tab_possessi.rds"))
saveRDS(pbp_finali, file.path(CARTELLA, "pbp_finali.rds"))
write.csv(versione_dati, file.path(CARTELLA, "versione_dati.csv"), row.names = FALSE)
write.csv(scarti, file.path(CARTELLA, "scarti.csv"), row.names = FALSE)

cat("\nPreparazione dei dati completata. File salvati in", normalizePath(CARTELLA), "\n")
print(scarti)
