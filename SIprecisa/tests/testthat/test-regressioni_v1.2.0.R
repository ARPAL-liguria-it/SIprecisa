# Warnings shown in the console while the app was running (v1.1.1)

test_that("the session information is complete and it does not run Quarto", {
  expect_silent(platform <- session_platform())
  expect_true(all(lengths(platform) == 1))
  expect_true(all(nzchar(unlist(platform))))
  expect_equal(platform$version, R.version.string)

  r <- shiny::reactiveValues(estimate03 = shiny::reactiveValues())
  expect_no_warning(
    shiny::testServer(mod_report04_server, args = list(r = r), {
      expect_equal(r$report04$info$platform$version, R.version.string)
    })
  )
})

test_that("clicks on the plot are read without warnings and select the outliers", {
  for (aim in c("riprec", "rip")) {
    module <- switch(aim, riprec = mod_estimate031_riprec_server,
                     rip = mod_estimate032_rip_server)
    mydata <- data.table::data.table(analita = factor("A"),
                                     misura1 = c(1:9, 20) / 10,
                                     misura2 = c(2:10, 21) / 10)
    results <- function(mydata) {
      shiny::reactiveValues(
        aim01 = shiny::reactiveValues(aim = aim),
        loadfile02 = shiny::reactiveValues(
          data = mydata, parvar = "analita", responsevar = "misura1",
          secondresponsevar = "misura2", parlist = factor("A")
        ),
        estimate03 = shiny::reactiveValues(myparameter = "A")
      )
    }
    # other warnings, not related to the clicks, are not considered here
    messages <- character()
    collect <- function(expr) {
      withCallingHandlers(expr, warning = function(w) {
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
    }

    # without data there is no plot
    collect(shiny::testServer(module, args = list(r = results(NULL)), {
      session$flushReact()
      expect_false(plot_drawn())
    }))

    collect(shiny::testServer(module, args = list(r = results(mydata)), {
      session$setInputs(udm = "mg/L", significance = "0.95")
      expect_true(plot_drawn())
      expect_false(any(is_outlier()))

      # the first click removes the point, the second one restores it
      click <- function(x) {
        session$rootScope()$setInputs(`plotly_click-boxplot` = x)
        session$flushReact()
      }
      click('[{"curveNumber":1,"pointNumber":9,"key":10}]')
      expect_equal(which(is_outlier()), 10)
      click(NULL)
      click('[{"curveNumber":1,"pointNumber":9,"key":10}]')
      expect_false(any(is_outlier()))
    }))

    expect_false(any(grepl("plotly_click", messages)), info = aim)
  }
})

test_that("the results are not direct children of a card, which would split the text", {
  uis <- list(mod_estimate031_riprec_output_ui("x"),
              mod_estimate032_rip_output_ui("x"),
              mod_estimate033_recuno_output_ui("x"))

  for (ui in uis) {
    html <- gsub("\\s+", " ", as.character(ui))
    outputs <- gregexpr("<div [^>]*shiny-html-output", html)[[1]]
    wrapped <- gregexpr("<div> <div [^>]*shiny-html-output", html)[[1]]
    expect_gt(outputs[1], 0)
    expect_length(wrapped, length(outputs))
    expect_gt(wrapped[1], 0)
  }
})

test_that("the legend of the report plots does not depend on the removed points", {
  # no Rplots.pdf in the folder of the tests
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # colours of the points in the legend
  legend_colours <- function(plot) {
    grobs <- ggplot2::ggplotGrob(plot)
    find_points <- function(x) {
      if (inherits(x, "points")) return(list(x$gp$col))
      children <- if (inherits(x, "gtable")) x$grobs else x$children
      unlist(lapply(children, find_points), recursive = FALSE)
    }
    legend <- grobs$grobs[grepl("guide-box", grobs$layout$name)]
    unlist(lapply(legend, find_points))
  }

  mydata <- data.table::data.table(misura1 = c(10, 10.2, 9.9, 10.1, 10, 10.3),
                                   misura2 = c(10.1, 10, 10, 10.2, 10.1, 10))
  for (removed in list(rep("no", 6), c("s\u00EC", rep("no", 5)))) {
    mydata$rimosso <- removed
    plots <- list(
      ggboxplot_riprec(mydata, "misura1", refvalue = 0, refuncertainty = 0,
                       conflevel = 0.95, udm = "mg/L"),
      ggboxplot_rip(mydata, "misura1", "misura2", udm = "mg/L")[[1]]
    )
    for (i in plots) {
      expect_equal(unname(legend_colours(i)), c("#999999FF", "#000000FF"))
    }
  }
})

test_that("only tables can be split between pages of the pdf report", {
  report <- knit_template(report_params("riprec"), "pdf")
  rules <- grep("breakable: true", report, value = TRUE)
  expect_length(rules, 1)
  expect_match(rules, 'figure.where(kind: "quarto-float-tbl")', fixed = TRUE)
})

test_that("the analytes follow the order of the file, not the alphabetical one", {
  analytes <- c("zinco", "boro", "Arsenico", "nichel")
  csv <- tempfile(fileext = ".csv")
  # the rows of the analytes are mixed: their first appearance is considered
  data.frame(analita = rep(analytes, 6), misura1 = 1:24 / 10) |>
    write.csv2(csv, row.names = FALSE, quote = FALSE)

  r <- shiny::reactiveValues(aim01 = shiny::reactiveValues(aim = "riprec"))
  shiny::testServer(mod_loadfile02_server, args = list(r = r), {
    session$setInputs(file = list(name = "x.csv", datapath = csv))
    session$setInputs(parvar = "analita", responsevar = "misura1")
    expect_equal(as.character(parlist()), analytes)
    # used for the menu
    expect_equal(levels(parlist()), analytes)

    saved <- c("myparameter", sort(analytes))
    results <- lapply(setNames(saved, saved), function(x) list(saved = TRUE))
    expect_named(report_results(list(estimate03 = results,
                                     loadfile02 = list(parlist = parlist()))),
                 analytes)
  })
})

test_that("the order in the report does not depend on the order of saving", {
  for (aim in c("riprec", "rip", "recuno")) {
    params <- app_params(aim, c("ferro", "boro"))
    for (format in c("pdf", "docx")) {
      headings <- grep("^# +(boro|ferro)", knit_template(params, format), value = TRUE)
      expect_equal(trimws(sub("^# +", "", headings)), c("boro", "ferro"),
                   info = paste(aim, format))
    }
  }
})

test_that("the pages of the Leggimi menu are up to date", {
  read_page <- function(x) readLines(app_sys("rmd", x), encoding = "UTF-8")

  # the first version of the list is the installed one
  versions <- grep("^- +v[0-9]", read_page("news.Rmd"), value = TRUE)
  expect_match(versions[1], paste0(app_version(), "[ ,]"))

  # versions and results of the checks are not written by hand in this page
  readme <- read_page("readme.Rmd")
  expect_false(any(grepl("badge|versione [0-9]+[.][0-9]", readme)))

  # relative bias of the first example, in percent of the reference value
  sifilone <- data.frame(misura = c(2.860, 3.113, 2.938, 3.107, 3.071,
                                    2.838, 3.109, 3.088, 3.012, 2.746))
  bias <- 100 * (mean(sifilone$misura) - 3.032) / 3.032
  expect_true(any(grepl(sprintf("%.2f%%", bias), read_page("examples_usage.Rmd"),
                        fixed = TRUE)))
})

test_that("each option shows its own instructions", {
  uis <- list("031_riprec" = mod_estimate031_riprec_output_ui("x"),
              "032_rip" = mod_estimate032_rip_output_ui("x"),
              "033_recuno" = mod_estimate033_recuno_output_ui("x"))

  for (i in names(uis)) {
    help <- app_sys("rmd", paste0("help_estimate", i, ".Rmd")) |>
      shiny::includeMarkdown() |>
      as.character()
    expect_true(grepl(help, as.character(uis[[i]]), fixed = TRUE), info = i)
  }
})
