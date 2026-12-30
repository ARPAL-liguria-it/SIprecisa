# Regression tests for the defects fixed in v1.3.0.
# The same defects were fixed in SIconfronta v1.2.1 and v1.3.0.

single <- data.table::data.table(analita = factor(rep(c("A", "B"), each = 8)),
                                 misura1 = c(10, 10.2, 9.9, 10.1, 10, 10.3, 9.8, 15,
                                             20, 20.2, 19.9, 20.1, 20, 20.3, 19.8, 25))
paired <- data.table::data.table(analita = factor(rep(c("A", "B"), each = 10)),
                                 misura1 = c(10, 10.2, 9.9, 10.1, 10, 10.3, 10, 10.1, 9.8, 15,
                                             20, 20.2, 19.9, 20.1, 20, 20.3, 20, 20.1, 19.8, 25),
                                 misura2 = rep(c(10.1, 20.1), each = 10))

new_r <- function(aim, data) {
  reactiveValues(
    aim01 = reactiveValues(aim = aim),
    loadfile02 = reactiveValues(data = data, parvar = "analita",
                                responsevar = "misura1",
                                secondresponsevar = "misura2",
                                parlist = factor(levels(data$analita)))
  )
}

# the client sends the event also when its value does not change
click_point <- function(session, key) {
  root <- session$rootScope()
  root$setInputs(`plotly_click-boxplot` = sprintf(
    '[{"curveNumber":1,"pointNumber":%s,"key":%s}]', key - 1, key
  ))
  session$flushReact()
}

set_inputs <- function(session, aim, refvalue = 10, submit = 1) {
  values <- list(significance = "0.95", udm = "mg", refvalue = refvalue, refuncertainty = 0)
  names(values) <- paste0(aim, "-", names(values))
  do.call(session$setInputs, values)
  do.call(session$setInputs, stats::setNames(list(submit), paste0(aim, "-submit")))
}

# D7: the rows after an empty or incomplete one were silently discarded ----
write_csv <- function(...) {
  path <- tempfile(fileext = ".csv")
  writeLines(c(...), path)
  path
}

load_message <- function(path, aim = "riprec", second = "misura2") {
  message <- NULL
  testServer(mod_loadfile02_server,
             args = list(r = reactiveValues(aim01 = reactiveValues(aim = aim))), {
    session$setInputs(file = list(name = "x.csv", datapath = path))
    session$setInputs(parvar = "analita", responsevar = "misura1")
    if (aim == "rip") session$setInputs(secondresponsevar = second)
    if (aim == "recuno") session$setInputs(uncertaintyvar = second)
    # the message is shown in place of the table
    message <<- tryCatch({output$datatable; ""}, error = conditionMessage)
    session$setInputs(yesbtn = 1)
    if (nzchar(message)) {
      expect_null(r$loadfile02$data)
    } else {
      expect_s3_class(r$loadfile02$data, "data.table")
    }
  })
  message
}

test_that("D7: files that are not completely read are refused", {
  header <- "analita,misura1"
  rows <- paste0("Cu,", 1:6)
  expect_equal(load_message(write_csv(header, rows)), "")
  for (wrong in c("", "Cu", "Cu,5,6")) {
    expect_match(load_message(write_csv(header, rows, wrong, rows)),
                 "non \u00E8 stato letto per intero.*riga 8", info = wrong)
  }
})

test_that("D7: files with empty cells are refused with a clear message", {
  header <- "analita,misura1"
  rows <- paste0("Cu,", 11:17 / 10)
  expect_match(load_message(write_csv(header, rows[1], "Cu,", rows[-1])),
               "1 cella vuota: riga 3, colonna misura1", fixed = TRUE)
})

test_that("D7: the two series and the uncertainty are in different columns", {
  pairs <- write_csv("analita,misura1,misura2", paste0("Cu,", 11:18 / 10, ",", 12:19 / 10))
  expect_equal(load_message(pairs, "rip"), "")
  expect_match(load_message(pairs, "rip", "misura1"), "due colonne diverse")

  value <- write_csv("analita,misura1,misura2", "Cu,1.5,0.1")
  expect_equal(load_message(value, "recuno"), "")
  expect_match(load_message(value, "recuno", "misura1"), "due colonne diverse")
  expect_match(load_message(write_csv("analita,misura1,misura2", "Cu,1.5,-0.1"), "recuno"),
               "negativi")
})

# D8: a removed point was not restored by a second click ----
test_that("D8: clicking twice on the same point restores it", {
  for (aim in c("riprec", "rip")) {
    module <- switch(aim, riprec = mod_estimate031_riprec_server,
                     rip = mod_estimate032_rip_server)
    r <- isolate(new_r(aim, if (aim == "riprec") single else paired))
    isolate(r$estimate03 <- reactiveValues(myparameter = "A", A = list(saved = FALSE)))
    testServer(module, args = list(r = r), {
      session$setInputs(udm = "mg", significance = "0.95", refvalue = 10, refuncertainty = 0)
      for (i in 1:3) {
        click_point(session, 2)
        expect_equal(which(is_outlier()), if (i %% 2 == 1) 2 else integer(0),
                     info = paste(aim, i))
      }
    })
  }
})

# D9: identical values closed the session ----
test_that("D9: identical values are reported and can't be saved", {
  for (aim in c("riprec", "rip")) {
    mydata <- data.table::copy(if (aim == "riprec") single else paired)
    mydata$misura1 <- 10
    testServer(mod_estimate03_server, args = list(r = isolate(new_r(aim, mydata))), {
      session$flushReact()
      session$setInputs(parameter = "A")
      set_inputs(session, aim)
      expect_equal(savedel_flag(), "cantsave", info = aim)
      expect_match(tryCatch(output[[paste0(aim, "-shapirotest")]], error = conditionMessage),
                   "tutti uguali", info = aim)
    })
  }
})

# D10: the removed points of a saved analyte were lost ----
test_that("D10: a restored analyte keeps its own removed points", {
  for (aim in c("riprec", "rip")) {
    outlier <- if (aim == "riprec") 8 else 10
    mydata <- if (aim == "riprec") single else paired
    testServer(mod_estimate03_server, args = list(r = isolate(new_r(aim, mydata))), {
      session$flushReact()
      session$setInputs(parameter = "A")
      set_inputs(session, aim)
      click_point(session, outlier)
      session$setInputs(save = 1)
      saved <- r$estimate03$A
      expect_equal(which(saved$data$rimosso == "s\u00EC"), outlier)

      # clicks on a saved analyte are ignored
      click_point(session, 1)

      session$setInputs(parameter = "B")
      set_inputs(session, aim, refvalue = 20, submit = 2)
      session$setInputs(save = 2)
      expect_true(all(r$estimate03$B$data$rimosso == "no"))

      session$setInputs(parameter = "A")
      set_inputs(session, aim, submit = 3)
      session$setInputs(delete = 1)
      set_inputs(session, aim, submit = 4)
      expect_equal(savedel_flag(), "save", info = aim)
      session$setInputs(save = 3)
      for (i in c("data", "summary", "normality_html", "outliers_html", "ttest_html",
                  "trueness_html", "precision_html")) {
        expect_equal(r$estimate03$A[[i]], saved[[i]], info = paste(aim, i))
      }
    })
  }
})

# D11: numbers with dots were read as text ----
test_that("D11: files with semicolons and dots are imported, unless commas are also used", {
  read <- function(...) csvimport(write_csv(...))
  # integers in another column
  data <- read("a;v;u", "x;1.5;1", "x;-2.25;2")
  expect_equal(data$v, c(1.5, -2.25))
  expect_equal(data$u, 1:2)
  # exponents
  expect_equal(read("a;v", "x;1.5e-3", "y;2.5")$v, c(0.0015, 2.5))
  # 1.234 could be a number with a thousands separator
  expect_s3_class(read("a;v;u", "x;1.234;1,5", "x;2.345;2,5")$v, "factor")
  # texts are not converted
  expect_s3_class(read("a;v", "x;1.5", "y;2.5 mg")$v, "factor")
})

# D12: characters provided by the user were read as formatting marks ----
test_that("D12: units of measurement are printed as they are", {
  expect_equal(htmltormarkdown("Bias = 1 mg_P/L_tot</br>"),
               "Bias = 1 mg\\_P/L\\_tot  \n ")
  expect_equal(htmltormarkdown("E<sub>n</sub> 1--2 x<5"), "$E_n$ 1-\\-2 x\\<5")
  expect_true(is.na(htmltormarkdown(NA)))
})

# Minimum number of values ----
test_that("the minimum number of values of each option is unchanged", {
  problem <- function(n, ...) {
    test_problem(data.frame(response = seq_len(n), outlier = logical(n)), ...)
  }
  expect_match(problem(5, minval = 6L), "almeno 6 valori")
  expect_null(problem(6, minval = 6L))
  expect_match(problem(0, minval = 1L), "almeno un valore")
  expect_null(problem(1, minval = 1L))
  # removed values are not considered
  removed <- data.frame(response = 1:6, outlier = c(TRUE, rep(FALSE, 5)))
  expect_match(test_problem(removed, minval = 6L), "almeno 6 valori")

  r <- isolate(new_r("rip", paired[1:8, ]))
  isolate(r$estimate03 <- reactiveValues(myparameter = "A", A = list(saved = FALSE)))
  testServer(mod_estimate032_rip_server, args = list(r = r), {
    session$setInputs(udm = "mg", significance = "0.95")
    expect_true(r$estimate03x$sufficient)
    expect_match(output$precision, "Limite")
    # with 7 pairs the tests are still available, the performances are not
    keys(1)
    session$flushReact()
    expect_false(r$estimate03x$sufficient)
    expect_match(output$shapirotest, "W = ")
    expect_error(output$precision, "almeno 8 valori")
  })
})
