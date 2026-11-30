# Il fallo come strategia nei finali di partita: analisi e modelli predittivi sui dati NBA

Tesi di laurea triennale in Scienze Statistiche ed Economiche, Università degli Studi di Milano-Bicocca, A.A. 2025/26.

- **Autore:** Matteo Montrasio
- **Relatore:** Prof. Matteo Borrotti

## Di cosa tratta

Negli ultimi minuti di una partita di pallacanestro la squadra in svantaggio può fare fallo di proposito per fermare il cronometro e riavere la palla. Kenter (2015) ha calcolato una soglia teorica che indica quando conviene iniziare a farlo.

La tesi usa i dati play-by-play NBA delle stagioni dalla 2022-23 alla 2025-26 (regular season, ultimi 2 minuti del quarto quarto e dei supplementari, squadra sotto di 1-9 punti) per:

1. descrivere quanti falli intenzionali vengono fatti, quando e con quali conseguenze;
2. confrontare il comportamento reale delle squadre con la soglia di Kenter;
3. prevedere la scelta di iniziare a fare fallo con sei modelli di classificazione: regressione logistica, analisi discriminante lineare e quadratica, albero di classificazione, k-NN e random forest.

Il possesso e il bonus non sono presenti nei dati e vengono ricostruiti dagli eventi. Il fallo intenzionale è misurato con due definizioni: una stretta (falli etichettati come *Personal Take Foul*) e una estesa (che aggiunge i *Personal Foul* commessi entro 5 secondi dall'inizio dell'azione).

## Contenuto del repository

```
codice/
  1_preparazione_dati.R         download dei dati, pulizia, ricostruzione di possesso e bonus, definizioni di fallo
  2_verifiche_dati.R            controlli sui dati e verifica della soglia dei 5 secondi
  3_analisi_descrittiva.R       analisi descrittiva (capitolo 4)
  4_confronto_soglia_kenter.R   confronto con la soglia di Kenter (capitolo 5)
  5_modelli_predittivi.R        modelli predittivi (capitolo 6)
  funzioni_comuni.R             funzioni usate dagli script 3, 4 e 5
  versione_dati_tesi.csv        data di download e firma md5 dei file di dati usati nella tesi
tesi/
  tesi.tex, capitoli/, media/, bibliografia.bib   sorgenti LaTeX della tesi
  Tesi - Matteo Montrasio.pdf                     tesi in PDF
```

## Dati

I dati provengono dal progetto open source [hoopR](https://github.com/sportsdataverse/hoopR-nba-data) (sportsdataverse) e non sono inclusi nel repository. Lo script `1_preparazione_dati.R` li scarica automaticamente nella cartella `codice/dati/` (circa 20 MB per stagione).

I file di hoopR vengono a volte rielaborati. Per verificare di lavorare sulla stessa versione dei dati usata nella tesi, confronta le firme md5 in `codice/dati/versione_dati.csv` (creato da `1_preparazione_dati.R`) con quelle in `codice/versione_dati_tesi.csv`.

## Come riprodurre le analisi

Le analisi sono state svolte con R 4.5.1.

1. Installa i pacchetti:

   ```r
   install.packages(c("arrow", "dplyr", "data.table", "ggplot2", "tidyr",
                      "rpart", "rpart.plot", "randomForest"))
   ```

   MASS e class sono già inclusi nell'installazione di R.

2. Imposta come cartella di lavoro la cartella `codice` (per esempio con `setwd()`, oppure dalla riga commentata all'inizio di ogni script).

3. Esegui gli script nell'ordine indicato dal numero nel nome, da `1_preparazione_dati.R` a `5_modelli_predittivi.R`. Ogni script controlla che i conteggi ricevuti dal precedente siano quelli attesi e si ferma con un errore in caso contrario.

I risultati (tabelle in CSV e grafici) vengono salvati nelle cartelle `risultati_descrittiva/`, `risultati_kenter/` e `risultati_modelli/`.

## Riferimento principale

Kenter, F. H. J. (2015). *An analysis of the basketball endgame: when to foul when trailing and leading*. MIT Sloan Sports Analytics Conference, Boston.
