# =====================================================================
# Tesi: falli intenzionali di fine partita NBA
# Funzioni usate da piu' script (analisi descrittiva, confronto con Kenter, modelli): si caricano con
#   source("funzioni_comuni.R")
# dopo library(ggplot2) e dopo aver definito USCITA (cartella dei risultati).
# =====================================================================

# Soglia di Kenter: secondi rimasti sotto i quali la squadra sotto di p
# punti dovrebbe fare fallo. Per p = 1 e 2 il riferimento e' 30 secondi.
soglia_kenter <- function(p) ifelse(p <= 2, 30, 13.82 + 10.32 * p)

# Gruppi per possessi di svantaggio: 1-3 punti (un possesso), 4-6, 7-9
GRUPPI <- c("1-3 punti", "4-6 punti", "7-9 punti")
gruppo_svantaggio <- function(p) GRUPPI[ceiling(p / 3)]

# Stile dei grafici: sfondo bianco e testo grande
tema <- theme_bw(base_size = 14) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

# Salva un grafico nella cartella USCITA dello script che la chiama
salva <- function(nome, grafico, larghezza = 9, altezza = 6) {
  ggsave(file.path(USCITA, nome), grafico, width = larghezza, height = altezza, dpi = 150, bg = "white")
}
