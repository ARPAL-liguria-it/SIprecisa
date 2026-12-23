# Minimal content of the r reactiveValues, as passed to the report templates.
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
      logo = system.file("rmd", "logo.pdf", package = "SIprecisa"),
      expaim = "scopo", method = "metodo", samples = "campioni",
      workers = "operatori", instrument = "strumento",
      description = "descrizione", discussion = "discussione",
      content = c("normality", "precision", "trueness"),
      # fixed values: the test must not depend on the machine. Backslashes in
      # Windows paths, moreover, are not handled by the LaTeX template
      info = list(platform = list(version = "R version", os = "Linux"))
    )
  )
}

# The template is knitted to markdown only: neither pandoc nor LaTeX are needed
knit_template <- function(template, aim) {
  workdir <- tempfile("report")
  dir.create(workdir)
  olddir <- setwd(workdir)
  on.exit(setwd(olddir), add = TRUE)

  file.copy(system.file("rmd", template, package = "SIprecisa"), "report.Rmd")
  myenv <- new.env(parent = globalenv())
  myenv$params <- report_params(aim)
  output <- knitr::knit("report.Rmd", output = "report.md",
                        envir = myenv, quiet = TRUE)
  readLines(output, encoding = "UTF-8")
}
