# SIprecisa v1.3.0

Correzioni all'importazione dei dati: i report già emessi vanno riesaminati se il file csv
aveva righe vuote o incomplete.

* I file csv letti solo in parte sono rifiutati: le righe dopo una riga vuota o incompleta
  erano scartate senza avviso.
* I file csv con celle vuote sono rifiutati, indicando riga e colonna.
* Le due serie di risposte, o la risposta e la sua incertezza estesa, devono essere in colonne
  diverse. Le incertezze estese negative sono rifiutate.
* I file csv con punto e virgola e separatore decimale punto sono importati anche se contengono
  colonne di numeri interi.

Altre correzioni:

* Un secondo clic sullo stesso punto del grafico lo include di nuovo.
* I punti esclusi di un analita salvato non si perdono quando lo si seleziona di nuovo.
* I valori tutti uguali sono segnalati con un messaggio: prima l'app si interrompeva.
* I caratteri speciali nelle unità di misura sono riportati nei report come scritti.

Allineamento con SIconfronta:

* Le funzioni comuni alle due app sono in file identici (`R/utils_common.R`, `R/fct_loadfile02.R`).
* Il numero minimo di valori è definito in un solo punto; le soglie non cambiano.
* Le due app usano le stesse versioni di R (4.6.2) e dei pacchetti (CRAN al 29 dicembre 2026).
  Calcoli ed esiti non cambiano.

# SIprecisa v1.2.1

* Nei grafici dei report i punti sono disegnati al loro valore: prima erano spostati a caso anche in verticale.
  Tabelle, calcoli ed esiti non cambiano.

# SIprecisa v1.2.0

* Il report pdf è creato con Quarto e Typst: LaTeX non è più necessario.
* Il riepilogo Word contiene gli stessi grafici del report pdf.
* Nel riepilogo Word gli intervalli di confidenza riportano il trattino tra i due estremi.
* I testi inseriti dall'utente sono riportati come scritti, senza interpretare la sintassi Markdown.
* Il report riporta la versione di Quarto e di Typst.
* Eliminate le attese artificiali nella creazione dei report.
* Eliminati i warning su `quarto -V` e `plotly_click` all'uso dell'app: il pacchetto sessioninfo non è più necessario.
* L'esito del test di Shapiro-Wilk è mostrato nell'app su una sola riga.
* La legenda dei grafici nei report mostra sempre i simboli dei punti rimossi e non rimossi.
* Nel report pdf i grafici non sono più separati dalla loro didascalia.
* Gli analiti seguono l'ordine del file csv sia nel menu di selezione sia nei report.
* Nella stima del recupero da un valore singolo sono mostrate le istruzioni corrette.
* Rimosso il badge test-coverage, che mostrava l'esito dell'ultimo test su GitHub e non quello della versione in uso.

# SIprecisa v1.1.1

Calculation fixes: previously issued reports may be affected.

- The t-test verdict was obtained by comparing strings: a significant bias could
  be reported as not significant when the experimental t was 10 or higher.
- The relative bias is now calculated on the reference value instead of the
  measured value.
- Values lower than 0.0001 are no longer shown as 0.

Traceability fixes:

- Results can't be saved when values are fewer than the required minimum, and
  stored results are never partially updated.
- Analytes selected but not saved no longer stop the pdf report or shift the
  figure captions.
- The reported version is the installed one instead of the latest GitHub release.
  The gh package and the internet connection are no longer required.

# SIprecisa v1.1.0

Added a dockerfile for docker and shinyproxy deployment.

# SIprecisa v1.0.1

Bug fixed in outlier tests.

# SIprecisa v1.0.0

First stable release.
