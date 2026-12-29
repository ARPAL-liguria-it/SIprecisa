# Minimal content of the r reactiveValues, as passed to the report template.
# "PIOMBO" was selected but never saved, "CADMIO" was saved.
report_params <- function(aim) {
  mydata <- data.table::data.table(
    misura1 = c(10, 10.2, 9.9, 10.1, 10, 10.3, 10, 10.1),
    misura2 = c(10.1, 10, 10, 10.2, 10.1, 10, 9.9, 10),
    rimosso = "no"
  )

  myplot <- switch(
    aim,
    "riprec" = ggboxplot_riprec(mydata, "misura1", refvalue = 10,
                                refuncertainty = 0, conflevel = 0.95,
                                udm = "mg/L"),
    "rip" = ggboxplot_rip(mydata, "misura1", "misura2", udm = "mg/L"),
    "recuno" = ggboxplot_recuno(data.frame(misura1 = 10, inc = 1),
                                "misura1", "inc", refvalue = 11,
                                refuncertainty = 1, udm = "mg/L")
  )

  list(
    aim01 = list(aim = aim, version = "v0.0.0"),
    loadfile02 = list(parlist = factor(c("PIOMBO", "CADMIO"),
                                       levels = c("PIOMBO", "CADMIO"))),
    estimate03 = list(
      myparameter = "CADMIO",
      saved_flag = 1,
      PIOMBO = list(saved = FALSE),
      CADMIO = list(
        saved = TRUE, udm = "mg/L", refvalue = 10, refuncertainty = 0,
        data = mydata,
        summary = data.frame(statistica = "n", misure = "8"),
        normality = "normality text", outliers = "outliers text",
        precision = "precision text", trueness = "trueness text",
        ttest = "ttest text", boxplot = myplot
      )
    ),
    estimate03x = list(),
    report04 = list(
      testmode = TRUE,
      expaim = "scopo", method = "metodo", samples = "campioni",
      workers = "operatori", instrument = "strumento",
      description = "descrizione", discussion = "discussione",
      content = c("normality", "precision", "trueness"),
      # fixed values: the test must not depend on the machine
      info = list(platform = list(version = "R version",
                                  pandoc = "C:\\Users\\ANDREA~1\\pandoc_1"))
    )
  )
}

# The results are calculated and saved by the modules of the app,
# "analytes" is the order in which they are saved
app_params <- function(aim, analytes = c("boro", "ferro")) {
  filename <- system.file("extdata", paste0("raw_sample_", aim, ".csv"),
                          package = "SIprecisa")
  mydata <- data.table::fread(filename)
  data.table::setnames(mydata, trimws(names(mydata)))
  mydata$analita <- factor(trimws(mydata$analita))
  valuevar <- ifelse(aim == "recuno", "misura", "misura1")

  r <- shiny::reactiveValues(
    aim01 = shiny::reactiveValues(aim = aim, version = "v0.0.0"),
    loadfile02 = shiny::reactiveValues(
      data = mydata, parvar = "analita", responsevar = valuevar,
      secondresponsevar = if (aim == "rip") "misura2",
      uncertaintyvar = if (aim == "recuno") "extunc",
      parlist = mydata$analita |> unique()
    )
  )

  results <- NULL
  shiny::testServer(mod_estimate03_server, args = list(r = r), {
    session$flushReact()
    set <- function(...) {
      values <- list(...)
      names(values) <- paste0(aim, "-", names(values))
      do.call(session$setInputs, values)
    }
    click <- 0
    for (i in analytes) {
      click <- click + 1
      session$setInputs(parameter = i)
      set(udm = "mg/L", significance = "0.95")
      if (aim != "rip") {
        set(refvalue = 1.7, refuncertainty = ifelse(aim == "recuno", 0.1, 0))
        set(submit = click)
      }
      session$setInputs(save = click)
    }
    results <<- shiny::isolate(
      lapply(shiny::reactiveValuesToList(r), shiny::reactiveValuesToList)
    )
  })

  results$report04 <- report_params("rip")$report04
  results
}

# The template is filled with the results: Quarto is not needed
knit_template <- function(params, format) {
  workdir <- tempfile("report")
  dir.create(workdir)
  on.exit(unlink(workdir, recursive = TRUE), add = TRUE)

  knit_report(workdir, params, format) |>
    readLines(encoding = "UTF-8")
}

# On the CI server Quarto must be available: the tests can't be skipped
skip_without_quarto <- function() {
  if (!identical(Sys.getenv("CI"), "true")) {
    testthat::skip_if(Sys.which("quarto") == "" && Sys.getenv("QUARTO_PATH") == "",
                      "Quarto is not available")
  }
}
