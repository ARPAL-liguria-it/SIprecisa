# SIprecisa: piano di miglioramento

Aggiornato il 23 dicembre 2026. Il piano punta a un software più semplice da
mantenere, più rapido e più facile da usare, in cui ogni risultato sia testato,
riproducibile e riconducibile alla versione che lo ha prodotto.

## Principi

1. **Un passo alla volta.** Correzioni, aggiornamento dei pacchetti e
   ristrutturazione non finiscono mai nello stesso rilascio: se un risultato
   cambia, la causa deve essere evidente.
2. **Prima il test, poi la modifica.** Ogni difetto corretto lascia un test.
3. **I numeri restano numeri.** Testo e arrotondamento si applicano solo alla fine.
4. **Prestazioni ed esperienza d'uso si misurano**, come i calcoli.

## Fase 0: correzione urgente (v1.1.1)

| Attività | Stato |
|---|---|
| Correzione dei sei difetti, con test di regressione | Fatto |
| Correzione della causa individuata per la CI fallita (`gh` rifiuta i nuovi token di GitHub) | Fatto, da confermare su GitHub |
| Protezione di `main` e `stable` | Da fare: richiede un amministratore del repository |
| Registrazione della non conformità e riesame dei report emessi | Da fare: laboratorio |

**Report da riesaminare**

- t-test con *t* sperimentale maggiore o uguale a 10 ed esito "non significativo";
- bias relativo, in tutti i report di giustezza: era riferito al valore misurato;
- valori inferiori a 0,0001, riportati come 0;
- report con valori esclusi e numero residuo inferiore al minimo (6 misure singole
  o 8 coppie);
- didascalie dei grafici, se un analita era stato selezionato ma non salvato;
- versione del software: era l'ultima pubblicata su GitHub, non quella installata.

**Protezione dei branch:** pull request obbligatoria, controlli `R-CMD-check` e
`test-coverage` superati, nessun push diretto o forzato.

## Fase 1: rete di sicurezza

- Casi di riferimento ISO e NIST in file versionati, confrontati con un calcolo
  indipendente.
- Test sulle proprietà: verdetto coerente con il p-value, recupero e bias coerenti
  tra loro, risultati indipendenti dall'ordine dei dati.
- Test completi dell'interfaccia con Playwright: caricamento, calcolo, esclusione,
  salvataggio, report. Gli stessi test valgono per Docker e per shinylive.
- Matrice requisito, norma, funzione, test, esito, generata dalla CI.
- Misura di riferimento dei tempi attuali, sul server e su un PC del laboratorio.

**Da decidere con il responsabile tecnico:** En usa l'intervallo al 95% della media
e non l'incertezza estesa del metodo; GESD esamina m+1 valori invece di m; per i
dati appaiati i gradi di libertà sono n-1.

## Fase 2: aggiornamento dei pacchetti

Aggiornamento a R 4.6 e ai pacchetti correnti, in un rilascio dedicato e senza altre
modifiche. I risultati devono coincidere con quelli della fase 1.

- Archivio dei pacchetti fissato a una data, non "latest".
- Stessa versione di R e di renv nel lockfile, nel Dockerfile e nella CI. Oggi il
  Dockerfile usa R 4.4.1 e renv 1.0.7, il lockfile R 4.4.3 e renv 1.1.4.
- Attenzione a ggplot2, che passa dalla serie 3 alla 4.

## Fase 3: struttura e dipendenze

**Struttura**

- golem resta l'architettura dell'app e data.table lo strumento per i dati.
- Funzioni di calcolo separate da Shiny, che restituiscono solo numeri.
- Un solo oggetto risultato per analita, al posto dello stato condiviso
  `r$estimate03x`.
- Un modulo comune ai tre scenari, oggi in gran parte duplicati.

**Scelta dei pacchetti**

Il nucleo (shiny, bslib, golem, data.table, htmltools, ggplot2) richiede 48 pacchetti
in totale. Conteggi sulle versioni CRAN di dicembre 2026.

| Pacchetto | Totale con il nucleo | Scelta |
|---|---|---|
| fs | 48 (già presente) | **Sì**, per file e cartelle temporanee |
| here | 50 | **Solo per sviluppo e test**: nell'app installata i file si trovano con `app_sys()` |
| quarto | 58 | **Sì**, al posto di rmarkdown come motore dei report |
| ggiraph | 69 | **Prima scelta** per i grafici interattivi |
| echarts4r | 80 | Alternativa |
| plotly | 80 | Da eliminare |
| DT, shinyjs, markdown, patchwork | | Da eliminare, se il prototipo lo conferma |
| covr, rcmdcheck, testthat | | Solo per lo sviluppo, fuori dalla produzione |

**Grafici interattivi.** echarts4r risolverebbe i problemi di plotly, ma non riduce
le dipendenze e lascia due versioni di ogni grafico: una per lo schermo e una per il
report. ggiraph rende interattivi i grafici ggplot2, con selezione dei punti e
suggerimenti al passaggio del mouse: lo stesso codice serve schermo e report.
Prima di decidere si realizza lo stesso grafico con entrambi, verificando selezione
dei punti, uso da tastiera e fluidità.

**Report con Quarto e Typst**

- Un solo modello `.qmd` per PDF (Typst) e Word, al posto dei due attuali.
- TeX Live esce dall'immagine Docker, che diventa più piccola e riproducibile.
- La versione di Quarto va fissata, perché include Typst.
- Da verificare: formato PDF/A per l'archiviazione e resa di formule e simboli.
- Si risolve anche un limite attuale: su Windows il report PDF può non compilarsi,
  perché LaTeX non accetta alcuni percorsi.

## Fase 4: rilascio automatico

1. **Pull request:** test, controllo del pacchetto, creazione dell'immagine e test
   dell'interfaccia su quella stessa immagine.
2. **Tag di versione:** immagine firmata, elenco dei componenti e rapporto di
   validazione.
3. **Approvazione** di una persona autorizzata (ISO/IEC 17025, §7.11).
4. **Installazione:** il server preleva l'immagine approvata, la verifica e la attiva.
   La versione precedente resta pronta per il ripristino.

Il server preleva le versioni e non ospita un runner GitHub: il repository è pubblico
e una pull request esterna potrebbe eseguirvi codice.

## Fase 5: esperienza d'uso e tracciabilità

- **Navigazione:** si può tornare indietro; i risultati superati vengono segnalati e
  ricalcolati. Oggi ogni passaggio è irreversibile.
- **Analiti:** elenco con lo stato di ciascuno (da fare, calcolato, salvato), al posto
  del menu a tendina.
- **Messaggi:** meno finestre di conferma e avvisi accanto al campo interessato.
- **Caricamento:** anteprima, file di esempio scaricabile ed errori con riga e colonna.
  Alcuni CSV con `;` e punto decimale oggi non vengono riconosciuti.
- **Campi vuoti:** un valore di riferimento mancante va segnalato, senza interrompere
  la sessione.
- **Esclusione dei dati:** motivazione obbligatoria, riportata nel report.
- **Accessibilità:** uso da tastiera, contrasto, informazioni non affidate al solo
  colore.
- **Report:** versione installata, impronta SHA-256 del file dati, utente e versioni
  dei pacchetti.
- **Prova sul campo:** alcuni operatori svolgono un caso reale prima e dopo; si
  registrano tempi, errori e difficoltà.

## Prestazioni

| Punto | Intervento |
|---|---|
| Creazione del report | Togliere le pause artificiali (`Sys.sleep`) e le chiamate a `gc()`; Typst al posto di LaTeX |
| Attesa del report | Creazione in background con avanzamento reale; oggi l'interfaccia avvisa di attese fino a dieci minuti |
| Avvio dell'app | Meno pacchetti e pagine di aiuto convertite in anticipo |
| Avvio da ShinyProxy | Container già pronti all'arrivo dell'utente |
| Calcoli | Un solo ricalcolo per modifica, grazie all'oggetto risultato unico |

La CI misura avvio, ricalcolo e report con 1, 10 e 30 analiti e segnala i
peggioramenti. Le soglie si fissano dopo la misura della fase 1.

## Fase 6: versione senza server

Shinylive esegue R nel browser e richiede solo un sito statico interno. È la strada
preferita rispetto a HTML e JavaScript, che obbligherebbero a riscrivere e rivalidare
i calcoli.

**Ostacolo principale: il report.** Quarto non funziona nel browser. Va provato il
compilatore Typst per browser, riutilizzando l'impostazione grafica della fase 3. In
alternativa, una pagina HTML stampabile.

Si parte da un prototipo con uno scenario. Si prosegue solo se:

- i risultati coincidono con quelli di R sul server;
- il report è accettato dalla qualità;
- l'avvio è accettabile sui PC del laboratorio;
- è definito come registrare utente e versione.

Segue un periodo in parallelo con la versione Docker.

## Decisioni necessarie

1. Chi approva i rilasci in produzione?
2. Il PDF deve mantenere l'aspetto attuale o basta lo stesso contenuto?
3. L'identità dell'utente deve comparire nel report?
4. Serve il formato PDF/A?
