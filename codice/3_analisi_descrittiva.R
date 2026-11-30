# =====================================================================
# Tesi: falli intenzionali di fine partita NBA
# Analisi descrittiva (capitolo 4 della tesi)
# =====================================================================
#
# Usa i file prodotti da 1_preparazione_dati.R nella cartella "dati":
#   tab_falli.rds      una riga per fallo (definizione estesa; stretta = TRUE
#                      per i falli etichettati)
#   tab_possessi.rds   una riga per possesso con la difesa sotto di 1-9
#   soglia_5s.csv      tassi per fascia di secondi (verifica dei 5 secondi)
#
# REGOLA FISSA: solo gli ultimi 2 minuti del 4° quarto e dei supplementari
# (i file della preparazione dei dati sono già limitati a questa finestra).
# Il "primo fallo" e il "fallo già fatto" si contano per periodo (vedi 1_preparazione_dati.R).
# Svantaggio 1-9 punti, raggruppato per possessi di svantaggio: 1-3 punti
# (un possesso), 4-6 (due), 7-9 (tre).
#
# Cosa produce, nella cartella "risultati_descrittiva":
#   p1_falli_stagione.csv, p1_falli_periodo.csv, p1_calo_falli.png
#   p2_secondi_margine.csv, p2_secondi_margine.png
#   p3_tassi_fasce.png
#   p4_liberi_stagione.csv
#   p5_esito_finale.csv
#   p6_dopo_primo_fallo.csv
#   p7_possessi_stagione.csv
#
# Pacchetti: install.packages(c("dplyr", "ggplot2", "tidyr"))
# =====================================================================

suppressMessages(library(dplyr))
library(ggplot2)

# setwd("percorso/della/cartella/codice")   # cartella che contiene questi script

DATI <- "dati"
USCITA <- "risultati_descrittiva"
dir.create(USCITA, showWarnings = FALSE)
source("funzioni_comuni.R", encoding = "UTF-8")   # gruppi di svantaggio, stile dei grafici, salva()

tab_falli <- readRDS(file.path(DATI, "tab_falli.rds"))
tab_possessi <- readRDS(file.path(DATI, "tab_possessi.rds"))
soglia_5s <- read.csv(file.path(DATI, "soglia_5s.csv"))

# Le due definizioni come due tabelle con la stessa struttura:
# "stretta" = solo falli etichettati, "estesa" = tutte le righe
falli_def <- bind_rows(
  tab_falli %>% filter(stretta) %>% mutate(definizione = "stretta"),
  tab_falli %>% mutate(definizione = "estesa")
) %>%
  mutate(definizione = factor(definizione, levels = c("stretta", "estesa")),
         margine = gruppo_svantaggio(svantaggio))

# Controllo: i conteggi devono tornare con la preparazione dei dati
attesi <- list(stretta = c(605, 562, 507, 456), estesa = c(892, 799, 776, 743))
for (d in names(attesi)) {
  oss <- as.numeric(table(falli_def$stagione[falli_def$definizione == d]))
  if (!identical(oss, attesi[[d]])) stop("Conteggi della definizione ", d, " diversi dalla preparazione dei dati")
}


etichetta_stagione <- function(anno) paste0(anno - 1, "-", sprintf("%02d", anno %% 100))

# ---------------------------------------------------------------------
# Punto 1. Falli per stagione e per periodo
# ---------------------------------------------------------------------

p1_stagione <- falli_def %>%
  group_by(definizione, stagione) %>%
  summarise(falli = n(), .groups = "drop")
p1_periodo <- falli_def %>%
  mutate(periodo = ifelse(periodo == 4, "quarto 4", paste("supplementare", periodo - 4))) %>%
  count(definizione, periodo, name = "falli")
cat("\nPunto 1. Falli per stagione\n"); print(as.data.frame(p1_stagione))
cat("\nPunto 1. Falli per periodo\n"); print(as.data.frame(p1_periodo))

# Grafico del calo (punto 7 del piano): barre per stagione, due definizioni
g_calo <- ggplot(p1_stagione, aes(x = etichetta_stagione(stagione), y = falli, fill = definizione)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = falli), position = position_dodge(width = 0.75), vjust = -0.4, size = 4.5) +
  scale_fill_manual(values = c(stretta = "grey40", estesa = "steelblue")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(title = "Falli intenzionali per stagione",
       x = "Stagione", y = "Falli (ultimi 2 minuti)", fill = "Definizione") +
  tema
salva("p1_calo_falli.png", g_calo)

# ---------------------------------------------------------------------
# Punto 2. Secondi rimasti al momento del fallo, per margine
# ---------------------------------------------------------------------

p2 <- falli_def %>%
  group_by(definizione, margine) %>%
  summarise(falli = n(),
            q1 = quantile(secondi, 0.25, type = 7),
            mediana = median(secondi),
            q3 = quantile(secondi, 0.75, type = 7),
            media = round(mean(secondi), 1),
            entro_30s = sum(secondi <= 30),
            quota_entro_30s = round(100 * entro_30s / falli, 1),
            oltre_60s = sum(secondi > 60),
            quota_oltre_60s = round(100 * oltre_60s / falli, 1),
            .groups = "drop")
cat("\nPunto 2. Secondi rimasti al fallo, per margine\n"); print(as.data.frame(p2))

g_sec <- ggplot(falli_def, aes(x = secondi)) +
  geom_histogram(binwidth = 5, boundary = 0, fill = "steelblue", colour = "white") +
  facet_grid(definizione ~ margine) +
  scale_x_reverse(breaks = seq(0, 120, 30)) +   # il tempo scorre verso destra
  labs(title = "Secondi rimasti al momento del fallo, per svantaggio",
       x = "Secondi rimasti nel periodo", y = "Falli (fasce di 5 s)") +
  tema
salva("p2_secondi_margine.png", g_sec, larghezza = 11, altezza = 7)

# ---------------------------------------------------------------------
# Punto 3. Verifica delle etichette: tassi per fascia di secondi
# ---------------------------------------------------------------------
# I numeri (Tabella 1 della verifica dei 5 secondi) sono già in soglia_5s.csv;
# qui solo il grafico. Le fasce 10-15 e 15-24 s sono più larghe: per
# confrontarle con le altre il tasso va diviso per la larghezza (tasso per secondo).

larghezza <- c(rep(1, 10), 5, 9)
p3 <- data.frame(
  fascia = factor(soglia_5s$fascia, levels = soglia_5s$fascia),
  `Squadra sotto, ultimi 2 minuti` = soglia_5s$tasso_sotto / larghezza,
  `Resto della partita` = soglia_5s$tasso_resto / larghezza,
  `Squadra in vantaggio, ultimi 2 minuti` = soglia_5s$tasso_sopra / larghezza,
  check.names = FALSE
) %>%
  tidyr::pivot_longer(-fascia, names_to = "gruppo", values_to = "tasso")
g_tassi <- ggplot(p3, aes(x = fascia, y = tasso, colour = gruppo, group = gruppo)) +
  geom_line(linewidth = 1) + geom_point(size = 2.5) +
  geom_vline(xintercept = 5.5, linetype = "dashed") +   # soglia dei 5 secondi
  annotate("text", x = 5.6, y = Inf, label = "soglia 5 s", hjust = 0, vjust = 1.5, size = 4.5) +
  labs(title = "Personal Foul per secondi dall'inizio dell'azione",
       x = "Secondi dall'inizio dell'azione",
       y = "Falli ogni 100 azioni, per secondo", colour = NULL) +
  expand_limits(y = 0) +
  guides(colour = guide_legend(nrow = 2)) +
  tema
salva("p3_tassi_fasce.png", g_tassi, larghezza = 10, altezza = 6.5)

# ---------------------------------------------------------------------
# Punto 4. Tiri liberi dopo il fallo
# ---------------------------------------------------------------------
# Fallo senza liberi = la squadra che fa fallo non era in bonus: solo rimessa.
# Con la sola etichetta Personal Take Foul i falli con un solo libero sono rari.

p4_riga <- function(d) {
  d %>% summarise(falli = n(),
                  senza_liberi = sum(ft_tentati == 0),
                  con_liberi = sum(ft_tentati > 0),
                  quota_con_liberi = round(100 * con_liberi / falli, 1),
                  liberi_tentati = sum(ft_tentati),
                  liberi_segnati = sum(ft_segnati),
                  perc_liberi = round(100 * liberi_segnati / liberi_tentati, 1),
                  punti_per_fallo_con_liberi = round(liberi_segnati / con_liberi, 3),
                  punti_per_fallo = round(liberi_segnati / falli, 3),
                  .groups = "drop")
}
p4 <- bind_rows(
  falli_def %>% group_by(definizione, stagione = as.character(stagione)) %>% p4_riga(),
  falli_def %>% group_by(definizione) %>% p4_riga() %>% mutate(stagione = "totale")
) %>% arrange(definizione, stagione)
cat("\nPunto 4. Tiri liberi\n"); print(as.data.frame(p4))

cat("\nPunto 4. Esito dei liberi per fallo con 2 liberi\n")
print(table(falli_def$definizione[falli_def$ft_tentati == 2],
            falli_def$ft_segnati[falli_def$ft_tentati == 2]))
cat("\nPunto 4. Liberi tentati per tipo di fallo (estesa)\n")
print(table(tab_falli$tipo_fallo, tab_falli$ft_tentati))
cat("\nPunto 4. Bonus calcolato contro liberi tirati (estesa)\n")
print(table(bonus = tab_falli$avversario_in_bonus, liberi = tab_falli$ft_tentati > 0))

# ---------------------------------------------------------------------
# Punto 5. Esito finale: vittorie della squadra sotto, con e senza fallo
# ---------------------------------------------------------------------
# Unità: possesso in cui la squadra sotto di 1-9 punti difende, fino al
# primo fallo intenzionale del periodo compreso (lo stesso campione della
# modelli predittivi). "Con fallo" = la squadra fa fallo in quel possesso. I possessi
# sono divisi per secondi rimasti e svantaggio all'inizio del possesso, così
# si confrontano situazioni simili. Solo descrizione: il confronto NON misura
# l'effetto del fallo, e la stessa squadra compare in più possessi
# "senza fallo". Con meno di 30 possessi la quota è poco affidabile.

p5_tab <- function(d, colonna) {
  d %>%
    mutate(secondi = cut(sec_inizio, breaks = c(-Inf, 15, 30, 60, 90, 120),
                         labels = c("0-15", "15-30", "30-60", "60-90", "90-120")),
           margine = gruppo_svantaggio(svantaggio),
           fallo = ifelse(.data[[colonna]] == 1, "con fallo", "senza fallo")) %>%
    group_by(secondi, margine, fallo) %>%
    summarise(possessi = n(), vittorie = sum(vittoria),
              quota_vittorie = round(100 * vittorie / possessi, 1), .groups = "drop") %>%
    mutate(affidabile = possessi >= 30)
}
p5 <- bind_rows(
  p5_tab(tab_possessi %>% filter(!gia_fallo), "y") %>% mutate(definizione = "stretta"),
  p5_tab(tab_possessi %>% filter(!gia_fallo_estesa), "y_estesa") %>% mutate(definizione = "estesa")) %>%
  relocate(definizione)
cat("\nPunto 5. Vittorie per secondi rimasti e svantaggio a inizio possesso\n")
print(as.data.frame(p5))

# Controllo: le celle sommano ai possessi del campione dei modelli predittivi
stopifnot(sum(p5$possessi[p5$definizione == "stretta"]) == sum(!tab_possessi$gia_fallo),
          sum(p5$possessi[p5$definizione == "estesa"]) == sum(!tab_possessi$gia_fallo_estesa))

# ---------------------------------------------------------------------
# Punto 6. Dopo il primo fallo: quota di possessi con un altro fallo
# ---------------------------------------------------------------------

p6 <- bind_rows(
  tab_possessi %>% filter(gia_fallo) %>% group_by(svantaggio) %>%
    summarise(possessi = n(), con_fallo = sum(y), .groups = "drop") %>% mutate(definizione = "stretta"),
  tab_possessi %>% filter(gia_fallo_estesa) %>% group_by(svantaggio) %>%
    summarise(possessi = n(), con_fallo = sum(y_estesa), .groups = "drop") %>% mutate(definizione = "estesa")
) %>% mutate(quota = round(100 * con_fallo / possessi, 1))
cat("\nPunto 6. Dopo il primo fallo\n"); print(as.data.frame(p6))
print(p6 %>% group_by(definizione) %>%
        summarise(possessi = sum(possessi), con_fallo = sum(con_fallo),
                  quota = round(100 * con_fallo / possessi, 1)))

# ---------------------------------------------------------------------
# Punto 7. Quota di possessi con fallo per stagione
# ---------------------------------------------------------------------

p7 <- tab_possessi %>% group_by(stagione) %>%
  summarise(possessi = n(),
            falli_stretta = sum(y), quota_stretta = round(100 * falli_stretta / possessi, 1),
            falli_estesa = sum(y_estesa), quota_estesa = round(100 * falli_estesa / possessi, 1))
cat("\nPunto 7. Possessi e falli per stagione\n"); print(as.data.frame(p7))

# ---------------------------------------------------------------------
# Salvataggio
# ---------------------------------------------------------------------

write.csv(p1_stagione, file.path(USCITA, "p1_falli_stagione.csv"), row.names = FALSE)
write.csv(p1_periodo, file.path(USCITA, "p1_falli_periodo.csv"), row.names = FALSE)
write.csv(p2, file.path(USCITA, "p2_secondi_margine.csv"), row.names = FALSE)
write.csv(p4, file.path(USCITA, "p4_liberi_stagione.csv"), row.names = FALSE)
write.csv(p5, file.path(USCITA, "p5_esito_finale.csv"), row.names = FALSE)
write.csv(p6, file.path(USCITA, "p6_dopo_primo_fallo.csv"), row.names = FALSE)
write.csv(p7, file.path(USCITA, "p7_possessi_stagione.csv"), row.names = FALSE)
cat("\nAnalisi descrittiva completata. File salvati in", normalizePath(USCITA), "\n")
