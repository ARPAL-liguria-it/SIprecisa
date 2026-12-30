#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#'
#' @noRd
#'
#' @import shiny
#' @importFrom bslib bs_theme bs_add_rules page_navbar nav_panel nav_menu nav_spacer

app_ui <- function(request) {
  tagList(
    # Leave this function for adding external resources
    golem_add_external_resources(),
    # Your application UI logic

    bslib::page_navbar(
      id = "navbar",
      theme = bslib::bs_theme(bootswatch = "cosmo",
                              version = 5,
                              navbar_bg = "#2780E3",
                              navbar_brand_font_size = "2rem") |>
        bslib::bs_add_rules(app_rules()),
      title = "SI precisa",
      window_title = "SI precisa",
      lang = "it",
      navbar_options = bslib::navbar_options(
        theme = "dark",
        collapsible = TRUE
      ),

      # Navbar items ----
      bslib::nav_panel("Scopo", value = "aim", mod_aim01_ui("scopo")),
      bslib::nav_panel("Dati", value = "data", mod_loadfile02_ui("dati")),
      bslib::nav_panel("Stime", value = "estimate", mod_estimate03_ui("stima")),
      bslib::nav_panel("Report", value = "report", mod_report04_ui("report")),
      bslib::nav_spacer(),
      bslib::nav_menu("Leggimi",
                      align = "right",
        bslib::nav_panel("Per iniziare", value = "readme",
                        includeMarkdown(
                          app_sys("rmd", "readme.Rmd")
                       )),
        bslib::nav_panel("Esempi", value = "examples",
                         includeMarkdown(
                           app_sys("rmd", "examples_usage.Rmd")
                         )),
        bslib::nav_panel("Validazione", value = "tests",
                         includeMarkdown(
                           app_sys("rmd", "test_details.Rmd")
                         )),
        bslib::nav_panel("Versioni", value = "news",
                         includeMarkdown(
                           app_sys("rmd", "news.Rmd")
                         )),
        bslib::nav_panel("Struttura", value = "structure",
                         includeMarkdown(
                           app_sys("rmd", "app_structure.Rmd")
                         ))
      )

    )
  )
}

#' Style rules of the application
#'
#' @description {bslib} hides the disabled items of the navigation bar, which are
#'  here the steps not yet available, and aligns the tabs next to the card title.
#'
#' @return a character value with CSS rules.
#'
#' @noRd
app_rules <- function() {
  paste(
    ".navbar .nav-link[disabled] { display: block !important; }",
    ".bslib-card .card-header.bslib-navs-card-title > .nav { flex: 0 1 auto; }",
    sep = "\n"
  )
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @noRd
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @importFrom shinyjs useShinyjs
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )

  tags$head(
    favicon(),
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "SI precisa",
    ),
    # Add here other external resources
    shinyjs::useShinyjs()
  )
}
