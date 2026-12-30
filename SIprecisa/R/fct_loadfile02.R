#' Importing CSV files
#'
#' @description The function imports csv files trying to identify the
#' field and decimal separator. Intended csv files supported can have
#'  \itemize{
#'    \item{a comma as field separator and a dot as decimal separator;}
#'    \item{a semicolon as field separator and a comma as decimal separator;}
#'    \item{a semicolon as field separator and a dot as decimal separator.}
#'  }
#'  All files to be imported must have strings as column headings.
#'
#' @param mypath a string with the path of the csv file to be imported.
#'
#' @return a {data.table} with the imported data. String are imported as factors.
#'
#' @export
#'
#' @import data.table
csvimport <- function(mypath){

  # reading the first row
  frow <- readLines(mypath, n= 1)

  # counting semicolons
  nsc <- lengths(regmatches(frow, gregexpr(";", frow)))

  # if no semicolons are detected, then the file is loaded with field delimiter
  # as comma and dot as decimal delimiter,
  # else the file is loaded with field separator
  # as semicolon and comma as decimal delimiter
  rawdata <- if(nsc == 0) {
    data.table::fread(mypath,
                      sep = ",", dec = ".",
                      header = "auto", stringsAsFactors = TRUE)
  } else {
    mydata <- data.table::fread(mypath,
                                sep = ";", dec = ",",
                                header = "auto", stringsAsFactors = TRUE)

    # some csv file may use semicolon as field delimiter and dot as decimal delimiter:
    # columns having only numbers separated by a dot are identified
    is_number <- "^[-+]?[0-9]*[.]?[0-9]+([eE][-+]?[0-9]+)?$"
    dotcol <- names(mydata)[vapply(mydata, function(x) {
      is.factor(x) && all(grepl(is_number, levels(x)))
    }, logical(1))]

    # dots are not converted if commas are used as decimal separator in other
    # columns: in that case 1.234 could be one thousand two hundred thirty-four
    commacol <- vapply(mydata, is.double, logical(1))

    if (!any(commacol) && length(dotcol) != 0) {
      mydata[, (dotcol) := lapply(.SD, function(x) as.numeric(levels(x))[x]),
             .SDcols = dotcol]
    }

    mydata

  }

}

#' Import a CSV file and check that it is complete
#'
#' @description \code{data.table::fread} stops at the first empty or irregular
#'  row and the following ones are discarded with just a warning in the console.
#'  Here the reason is returned, together with the position of the empty cells.
#'
#' @param mypath a string with the path of the csv file to be imported.
#'
#' @return a list with the imported \code{data} and a \code{problem}, being a
#'  message for the user or \code{NULL} for complete files.
#'
#' @noRd
csvimport_checked <- function(mypath) {
  problem <- NULL

  data <- withCallingHandlers(
    csvimport(mypath),
    warning = function(w) {
      text <- conditionMessage(w)
      if (grepl("Stopped early|Discarded single-line footer", text)) {
        row <- regmatches(text, regexpr("(?<=on line )[0-9]+", text, perl = TRUE))
        problem <<- paste0(
          "Il file non \u00E8 stato letto per intero: ",
          if (length(row) == 1) {
            sprintf("la riga %s \u00E8 vuota o ha", row)
          } else {
            "l'ultima riga ha"
          },
          " un numero di colonne diverso dalle altre. ",
          "Correggi il file e caricalo di nuovo."
        )
        invokeRestart("muffleWarning")
      }
    }
  )

  if (is.null(problem)) problem <- empty_cells(data)

  list(data = data, problem = problem)
}

#' Message with the position of the empty cells
#'
#' @param data a \code{data.frame} with the imported data.
#' @param maxcells the maximum number of cells to be listed.
#'
#' @return a character value or \code{NULL} if there are no empty cells.
#'
#' @noRd
#' @importFrom utils head
empty_cells <- function(data, maxcells = 5L) {
  is_empty <- vapply(data, function(x) is.na(x) | !nzchar(trimws(as.character(x))),
                     logical(nrow(data)))
  position <- which(matrix(is_empty, nrow = nrow(data)), arr.ind = TRUE)
  n <- nrow(position)

  if (n == 0) return(NULL)

  position <- position[order(position[, 1], position[, 2]), , drop = FALSE]
  # the first row of the file has the column names
  cells <- sprintf("riga %s, colonna %s", position[, 1] + 1,
                   names(data)[position[, 2]])

  sprintf("Il file contiene %s cell%s vuot%s: %s%s. Completa o elimina %s e carica di nuovo il file.",
          n, ifelse(n == 1, "a", "e"), ifelse(n == 1, "a", "e"),
          paste(utils::head(cells, maxcells), collapse = "; "),
          ifelse(n > maxcells, sprintf(" e altre %s", n - maxcells), ""),
          ifelse(n == 1, "la riga", "le righe"))
}
