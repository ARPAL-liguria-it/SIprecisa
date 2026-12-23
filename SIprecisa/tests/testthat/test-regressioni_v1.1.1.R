# Regression tests for the defects fixed in v1.1.1.
# For each defect at least one test failed on v1.1.0; the others check that the
# correct behaviour is unchanged.

# D1: the t-test verdict was obtained by comparing strings ----
test_that("D1: the t-test verdict agrees with the p-value for any t value", {
  base <- c(-1.2, -0.7, -0.1, 0.2, 0.6, 1.2)
  base <- (base - mean(base)) / (sd(base) / sqrt(length(base)))

  for (n_rep in c(1, 5)) {
    values <- rep(base, n_rep)
    values <- (values - mean(values)) / (sd(values) / sqrt(length(values)))

    for (signif in c(0.90, 0.95, 0.99)) {
      for (tvalue in c(0.5, 1.5, 1.9, 2.3, 3, 5, 9.99, 10, 12.3, 19.9, 25, 39,
                       99, 101, 250)) {
        # values has zero mean and unit standard error: t equals the shift
        res <- fct_ttest_riprec(data.frame(x = values + 1000 + tvalue), "x",
                                refvalue = 1000, significance = signif)
        pvalue <- t.test(values + 1000 + tvalue, mu = 1000)$p.value

        expect_equal(grepl("non \u00E8 statisticamente", res$result),
                     pvalue >= 1 - signif,
                     info = sprintf("t = %s, n = %s, confidence = %s",
                                    tvalue, length(values), signif))
      }
    }
  }
})

# D2: results could be saved after dropping below the minimum number of values ----
new_r <- function(aim, data, second = NULL) {
  reactiveValues(
    aim01 = reactiveValues(aim = aim),
    loadfile02 = reactiveValues(data = data, parvar = "analita",
                                responsevar = "misura1",
                                secondresponsevar = second,
                                parlist = factor("A")),
    estimate03 = reactiveValues(myparameter = "A", A = list(saved = FALSE))
  )
}

test_that("D2: single measurements below the minimum number can't be saved", {
  mydata <- data.table::data.table(analita = factor("A"),
                                   misura1 = c(10, 10.2, 9.9, 10.1, 10, 15))

  testServer(mod_estimate031_riprec_server,
             args = list(r = isolate(new_r("riprec", mydata))), {
    session$setInputs(significance = "0.95", udm = "mg", refvalue = 10,
                      refuncertainty = 0.5)
    session$setInputs(submit = 1)
    expect_true(r$estimate03x$sufficient)
    expect_equal(r$estimate03x$summary$misure[2], "6")
    six_values <- r$estimate03x$precision

    # the stored results are never a mix of old and new calculations
    keys(6)
    session$flushReact()
    expect_false(r$estimate03x$sufficient)
    expect_equal(r$estimate03x$summary$misure[2], "6")
    expect_equal(r$estimate03x$data$rimosso, rep("no", 6))
    expect_equal(r$estimate03x$precision, six_values)

    # including the value again restores the results
    keys(NULL)
    session$flushReact()
    expect_true(r$estimate03x$sufficient)
    expect_equal(r$estimate03x$precision, six_values)
  })
})

test_that("D2: paired measurements below the minimum number can't be saved", {
  mydata <- data.table::data.table(
    analita = factor("A"),
    misura1 = c(10, 10.2, 9.9, 10.1, 10, 10.3, 10, 10.1),
    misura2 = c(10.1, 10, 10, 10.2, 10.1, 10, 9.9, 10)
  )

  testServer(mod_estimate032_rip_server,
             args = list(r = isolate(new_r("rip", mydata, "misura2"))), {
    session$setInputs(significance = "0.95", udm = "mg")
    expect_true(r$estimate03x$sufficient)

    keys(1)
    session$flushReact()
    expect_false(r$estimate03x$sufficient)
    expect_equal(r$estimate03x$data$rimosso, rep("no", 8))
    expect_match(r$estimate03x$precision, "\u03BD = 7", fixed = TRUE)
  })
})

test_that("D2: the save button is neither shown nor active", {
  mydata <- data.table::data.table(analita = factor("A"),
                                   misura1 = c(10, 10.2, 9.9, 10.1, 10, 15))

  testServer(mod_estimate03_server,
             args = list(r = isolate(new_r("riprec", mydata))), {
    # the input is frozen while the list of analytes is updated
    session$flushReact()
    session$setInputs(parameter = "A")
    session$setInputs(`riprec-significance` = "0.95", `riprec-udm` = "mg",
                      `riprec-refvalue` = 10, `riprec-refuncertainty` = 0)
    session$setInputs(`riprec-submit` = 1)
    expect_equal(savedel_flag(), "save")

    r$estimate03x$sufficient <- FALSE
    session$flushReact()
    expect_equal(savedel_flag(), "cantsave")
    session$setInputs(save = 1)
    expect_false(r$estimate03$A$saved)

    r$estimate03x$sufficient <- TRUE
    session$flushReact()
    session$setInputs(save = 2)
    expect_true(r$estimate03$A$saved)
    expect_equal(savedel_flag(), "delete")
  })
})

# D3: analytes selected but not saved altered the report ----
test_that("D3: figure captions refer to the saved analyte only", {
  for (aim in c("riprec", "rip", "recuno")) {
    report <- knit_template("performances_report.Rmd", aim)

    expect_true(any(grepl("per l'analita CADMIO", report)), info = aim)
    expect_false(any(grepl("PIOMBO", report)), info = aim)
  }
})

test_that("D3: the editable summary includes the saved analyte only", {
  for (aim in c("riprec", "rip", "recuno")) {
    report <- knit_template("word_report.Rmd", aim)

    expect_true(any(grepl("CADMIO", report)), info = aim)
    expect_false(any(grepl("PIOMBO", report)), info = aim)
  }
})

test_that("the pdf and docx reports are created", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "pandoc is not available")

  for (template in c("word_report.Rmd", "performances_report.Rmd")) {
    is_pdf <- template == "performances_report.Rmd"
    if (is_pdf) {
      skip_if(Sys.which("pdflatex") == "", "LaTeX is not available")
    }

    for (aim in c("riprec", "rip", "recuno")) {
      # LaTeX handles neither the backslashes nor the short names of the paths
      # returned by tempfile() on Windows
      workdir <- file.path(normalizePath(tempdir(), winslash = "/"),
                           paste0("render_", aim, ifelse(is_pdf, "_pdf", "_docx")))
      dir.create(workdir)
      input <- file.path(workdir, "report.Rmd")
      output <- file.path(workdir, ifelse(is_pdf, "report.pdf", "report.docx"))
      file.copy(system.file("rmd", template, package = "SIprecisa"), input)
      capture.output(suppressMessages(
        render_report(input, output, report_params(aim))
      ))

      expect_equal(rawToChar(readBin(output, "raw", 2)),
                   ifelse(is_pdf, "%P", "PK"), info = paste(template, aim))
    }
  }
})

# D4: the reported version was the latest GitHub release ----
test_that("D4: the version is the installed one and is available offline", {
  expect_equal(app_version(),
               paste0("v", utils::packageVersion("SIprecisa")))
  expect_equal(get_golem_config("golem_version"),
               as.character(utils::packageVersion("SIprecisa")))

  testServer(mod_aim01_server, args = list(r = reactiveValues()), {
    session$setInputs(aim = "rip", yesbtn = 1)
    expect_equal(r$aim01$version, app_version())
  })
})

# D5: the relative bias was divided by the measured mean ----
test_that("D5: relative bias is calculated on the reference value", {
  multiple <- fct_trueness_riprec(data.frame(x = c(79, 80, 81, 80, 79, 81)),
                                  "x", refvalue = 100)
  single <- fct_trueness_recuno(data.frame(x = 80), "x", refvalue = 100)

  for (res in list(multiple, single)) {
    expect_equal(res$recovery, 80)
    expect_equal(res$relative_bias, -20)
    expect_equal(res$relative_bias, res$recovery - 100)
  }

  expect_true(is.na(fct_trueness_recuno(data.frame(x = 80), "x", 0)$relative_bias))
})

# D6: values lower than 0.0001 were shown as 0 ----
test_that("D6: small numbers keep their significant figures", {
  expect_equal(format_sigfig(9.9e-5, 3L), "0.0000990")
  expect_equal(format_sigfig(5.23e-5, 3L), "0.0000523")
  expect_equal(format_sigfig(-5.23e-7, 3L), "-0.000000523")
  expect_equal(format_sigfig(9.996e-5, 3L), "0.000100")
})

test_that("D6: the format of the other numbers is unchanged", {
  expect_equal(format_sigfig(0), "0.000")
  expect_equal(format_sigfig(9.996, 3L), "10.0")
  expect_equal(format_sigfig(99.99, 3L), "100")
  expect_equal(format_sigfig(1234.5, 3L), "1234")
  expect_equal(format_sigfig(123456), "123456")
  expect_equal(format_sigfig(-0.5, 3L), "-0.500")
  expect_equal(format_sigfig(NA_real_), "NA")
})
