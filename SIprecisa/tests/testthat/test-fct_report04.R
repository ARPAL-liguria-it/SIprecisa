aims <- c("riprec", "rip", "recuno")

docx_content <- function(file) {
  exdir <- tempfile("docx")
  utils::unzip(file, exdir = exdir)
  text <- file.path(exdir, "word", "document.xml") |>
    readLines(encoding = "UTF-8", warn = FALSE) |>
    paste(collapse = "")
  list(text = gsub("<[^>]+>", "", text),
       media = list.files(file.path(exdir, "word", "media")))
}

test_that("the text provided by the user is not interpreted", {
  expect_equal(escape_markdown("a_b @c {{< x >}} $5"),
               "a\\_b \\@c \\{\\{\\< x \\>\\}\\} \\$5")
  expect_equal(escape_markdown("```{=typst}"), "\\`\\`\\`\\{\\=typst\\}")
  expect_equal(escape_markdown("C:\\temp"), "C\\:\\\\temp")
  # accented letters and symbols are preserved
  expect_equal(escape_markdown("perch\u00E9 5 \u00B5L"), "perch\u00E9 5 \u00B5L")
  # line breaks and paragraphs are preserved
  expect_equal(escape_markdown(" a\r\n    b\n\n\nc "), "a\\\nb\n\nc")
  expect_equal(escape_markdown(NULL), "")
  expect_equal(escape_markdown(c("x", NA)), c("x", ""))
})

test_that("tables have an identifier and a caption", {
  mytable <- report_table(data.frame("| a_b |" = "x|y", n = 1.5, check.names = FALSE),
                          "id", "My caption.", widths = c(20, 80))
  expect_match(mytable, "::: {#tbl-id}", fixed = TRUE)
  expect_match(mytable, "\n: My caption.\n", fixed = TRUE)
  expect_match(mytable, paste0("|:", strrep("-", 20), "|:", strrep("-", 80), "|"),
               fixed = TRUE)
  expect_match(mytable, "&#124; a\\_b &#124;", fixed = TRUE)
  expect_match(mytable, "x&#124;y", fixed = TRUE)
  expect_no_match(mytable, "\\&#124;", fixed = TRUE)
})

test_that("only the saved results are reported, by the order of the file", {
  params <- list(loadfile02 = list(parlist = factor(c("Z", "B", "A"))),
                 estimate03 = list(myparameter = "A", saved_flag = 1,
                                   A = list(saved = TRUE), B = list(saved = FALSE),
                                   Z = list(saved = TRUE)))
  expect_named(report_results(params), c("Z", "A"))
})

test_that("captions depend on the reference value", {
  caption <- function(...) report_plot_caption("riprec", "Pb", list(...))
  expect_match(caption(refvalue = 0, refuncertainty = 0), "^Boxplot dei valori misurati")
  expect_match(caption(refvalue = 1, refuncertainty = 0), "di riferimento per")
  expect_match(caption(refvalue = 1, refuncertainty = 1), "incertezza estesa")
})

test_that("the report has the calculated results and a plot for each analyte", {
  for (aim in aims) {
    params <- app_params(aim)
    for (format in c("pdf", "docx")) {
      report <- knit_template(params, format) |> paste(collapse = "\n")
      info <- paste(aim, format)

      for (i in c("plot-1.png", "plot-2.png", "# boro", "# ferro")) {
        expect_true(grepl(i, report, fixed = TRUE), info = info)
      }
      expect_false(grepl("textendash|Error", report), info = info)
      expect_equal(grepl("liberamente modificabile", report), format == "docx",
                   info = info)
      # sections without results are not printed
      expect_equal(grepl("Shapiro-Wilk", report), aim != "recuno", info = info)
      expect_equal(grepl("giustezza", report), aim != "rip", info = info)
    }
  }
})

test_that("the report of single measurements has the expected values", {
  report <- knit_template(app_params("riprec"), "pdf")
  # boro: mean 1.989, standard deviation 0.0892, n 19, reference value 1.70
  expect_true(any(grepl("sperimentale = 14.1", report, fixed = TRUE)))
  expect_true(any(grepl("1.95 \u2013 2.03 mg/L", report, fixed = TRUE)))
  expect_true(any(grepl("Bias = 17.0", report, fixed = TRUE)))
  expect_true(any(grepl("statisticamente significativo", report)))
})

test_that("the pdf and docx files are created with their plots", {
  skip_on_cran()
  skip_without_quarto()

  for (aim in aims) {
    params <- app_params(aim)
    # it must not be possible to run code or to stop the rendering
    params$report04$description <- paste0(
      "5 $ @x #y {{< meta title >}}\n```{=typst}\n#panic()\n```\n---\na: b\n---"
    )

    pdf <- tempfile(fileext = ".pdf")
    render_report(pdf, params, "pdf")
    expect_equal(rawToChar(readBin(pdf, "raw", 4)), "%PDF", info = aim)

    docx <- tempfile(fileext = ".docx")
    render_report(docx, params, "docx")
    content <- docx_content(docx)
    expect_length(content$media, 2)
    expect_match(content$text, "#panic()", fixed = TRUE)
    expect_match(content$text, "typst 0.", fixed = TRUE)
    expect_no_match(content$text, "colwidths", fixed = TRUE)
    if (aim == "riprec") {
      expect_match(content$text, "1.95 \u2013 2.03 mg/L", fixed = TRUE)
    }
  }
})

test_that("the app creates both files", {
  skip_on_cran()
  skip_without_quarto()

  params <- app_params("rip")
  r <- do.call(reactiveValues, lapply(params, \(x) do.call(reactiveValues, x)))

  testServer(mod_report04_server, args = list(r = r), {
    session$setInputs(expaim = "scopo", content = "precision")
    expect_equal(rawToChar(readBin(output$makereport, "raw", 4)), "%PDF")
    expect_equal(rawToChar(readBin(output$getword, "raw", 2)), "PK")
  })
})

test_that("a missing Quarto is reported", {
  old <- Sys.getenv("QUARTO_PATH", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("QUARTO_PATH") else Sys.setenv(QUARTO_PATH = old))
  Sys.setenv(QUARTO_PATH = "/not/existing/quarto")

  expect_error(render_report(tempfile(), report_params("rip"), "pdf"),
               "Quarto non")
})
