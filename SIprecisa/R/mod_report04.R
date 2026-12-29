#' Report04 UI Function
#'
#' @description A shiny module for simple reporting in {pdf} and {docx}.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @return a text input (\code{expaim}), several area and text input (,
#' \code{method}, \code{instrument}, \code{samples},
#' \code{workers}, \code{description}, \code{discussion}),
#'  a group of check boxes (\code{content}) and two download button
#'  (\code{makereport} and \code{getword}).
#'
#' @noRd
#'
#' @import shiny
#' @importFrom bslib card card_header card_body layout_columns layout_column_wrap
mod_report04_ui <- function(id){
  ns <- NS(id)
  tagList(

    bslib::layout_columns(
      col_widths = c(7, 5),
      fill = FALSE,

    bslib::card(
      bslib::card_header(icon("hand-point-down"), "Aggiungi qualche informazione"),
      bslib::card_body(
        textAreaInput(ns("expaim"), label = "Scopo dell'esperimento",
                      rows = 5, width = "100%"),

        bslib::layout_columns(
          col_widths = c(6, 6),
          fill = FALSE,

          textInput(ns("method"), label = "Identificativo del metodo di misura",
                    width = "100%"),

          textInput(ns("instrument"), label = "Identificativo dello strumento di misura",
                    width = "100%"),

          textAreaInput(
            ns("samples"),
            label = "Campioni sottoposti a misura",
            rows = 3,
            width = "100%"
          ),

          textAreaInput(
            ns("workers"),
            label = "Operatori coinvolti nell'esperimento",
            rows = 3,
            width = "100%"
          )

        ),
        textAreaInput(ns("description"), label = "Descrizione dell'esperimento",
                      rows = 10, width = "100%"),
        textAreaInput(ns("discussion"), label = "Interpretazione dei risultati",
                      rows = 10, width = "100%")
      )
    ),

    bslib::layout_column_wrap(
      width = 1,
      heights_equal = "row",

    bslib::card(
      bslib::card_header(icon("hand-point-down"), "Seleziona cosa salvare"),
      bslib::card_body(

        checkboxGroupInput(ns("content"),
                       label = h4("Test e prestazioni da includere nel report"),
                       width = "80%",
                       choices = "",
                       selected = "")
        )
      ),

    bslib::card(
      bslib::card_header(icon("lightbulb"), "Suggerimento"),
      bslib::card_body(
        shiny::tags$p(
        "Una volta cliccato il tasto 'Crea un report archiviabile',
        non chiudere o ricaricare la pagina finch\u00E9 non troverai
        nella tua cartella Download un file pdf con il nome
        'performances_report-' seguito dalla data di oggi."
        ),

        shiny::tags$p(
        "Analogamente, cliccando sul tasto 'Crea un riepilogo modificabile',
        troverai nella tua cartella Download un file docx con il nome
        'word_report-' seguito dalla data di oggi."),

        shiny::tags$p(
        "Di solito bastano pochi secondi. Il tempo aumenta con il numero di
        parametri che hai salvato."
        )
      )
    )
    )
    ),

    tags$div(style = "padding-bottom: 15px",
      downloadButton(ns("makereport"), label = "Crea un report archiviabile",
                     width = '25%'),
      downloadButton(ns("getword"), label = "Crea un riepilogo modificabile",
                     width = '25%')
    )

  )
}

#' makereport Server Functions
#'
#' @description A shiny module for simple reporting in {pdf} and {docx}.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param r a {reactiveValues} with the results saved by the other modules.
#' @return a {pdf} or a {docx} report compiled by \code{render_report} from the
#'  \code{inst/report/report.qmd} template.
#'
#' @noRd
#'
#' @import data.table
#' @importFrom sessioninfo session_info
mod_report04_server <- function(id, r){
  moduleServer( id, function(input, output, session){
    ns <- session$ns

    # dinamically update the checkboxgroupinput ----
    observeEvent(r$estimate03$saved_flag, {
      mylist <- reactiveValuesToList(r$estimate03)
      mylist <- mylist[names(mylist) %notin% c("myparameter", "saved_flag")]
      # removing not saved results
      mylist <- sapply(mylist, function(x) isTRUE(x$saved)) |>
        (\(x) mylist[x])()

      normality <- sapply(mylist, function(x) ! is.na(x$normality)) |>
        sum() |>
        (\(x) ifelse(x >= 1, "normality", NA))()
      names(normality) <- "Normalit\u00E0 e outliers"

      trueness <- sapply(mylist, function(x) ! is.na(x$trueness)) |>
        sum() |>
        (\(x) ifelse(x >= 1, "trueness", NA))()
      names(trueness) <- "Giustezza"

      precision <- sapply(mylist, function(x) ! is.na(x$precision)) |>
        sum() |>
        (\(x) ifelse(x >= 1, "precision", NA))()
      names(precision) <- "Precisione"

      mychoices <- c(normality, trueness, precision)
      mychoices <- mychoices[!is.na(mychoices)]

      freezeReactiveValue(input, "content")
      updateCheckboxGroupInput(session,
                               "content",
                               choices = mychoices,
                               selected = mychoices)
    })

   sysdate <- ifelse(isTRUE(getOption("shiny.testmode")), "testdate",
                     Sys.Date() |> as.character())

    r$report04 <- reactiveValues(info = sessioninfo::session_info())

    # the same function is used for both the pdf and the docx files ----
    write_report <- function(file, format) {
      withProgress(message = "Sto scrivendo il report...", value = 0.3, {
        fields <- c("expaim", "samples", "workers", "method", "instrument",
                    "description", "discussion", "content")
        for (i in fields) {
          r$report04[[i]] <- input[[i]]
        }
        r$report04$testmode <- isTRUE(getOption("shiny.testmode"))

        params <- isolate(lapply(reactiveValuesToList(r), reactiveValuesToList))

        tryCatch(
          render_report(file, params, format),
          error = function(e) {
            showNotification("Non \u00E8 stato possibile creare il report.",
                             type = "error", duration = NULL)
            stop(e)
          }
        )
      })
    }

    output$makereport <- downloadHandler(
      filename = function() paste0("performances_report-", sysdate, ".pdf"),
      content = function(file) write_report(file, "pdf")
    )

    output$getword <- downloadHandler(
      filename = function() paste0("word_report-", sysdate, ".docx"),
      content = function(file) write_report(file, "docx")
    )

  })
}
