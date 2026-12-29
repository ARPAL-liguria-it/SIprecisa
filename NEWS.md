# SIprecisa v1.2.0

* Il report pdf è creato con Quarto e Typst: LaTeX non è più necessario.
* Il riepilogo Word contiene gli stessi grafici del report pdf.
* Nel riepilogo Word gli intervalli di confidenza riportano il trattino tra i due estremi.
* I testi inseriti dall'utente sono riportati come scritti, senza interpretare la sintassi Markdown.
* Il report riporta la versione di Quarto e di Typst.
* Eliminate le attese artificiali nella creazione dei report.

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
