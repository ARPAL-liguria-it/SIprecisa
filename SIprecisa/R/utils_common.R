# Functions shared by SIconfronta and SIprecisa.
# This file is the same in the two packages: any change must be copied to the
# other one, and it can be checked by dev/check_common.R.

#' Number of decimals for given significant figures
#'
#' @description The function returns the number of decimals required for given
#'  significant figures.
#'
#' @param value a number for which the number of decimals required to get the
#'    desired number of significant figures should be calculated
#' @param signif the number of desired significant figures
#'
#' @return The number of decimals required for the \code{signif} significant figures.
#'
#' @noRd
signiftodigits <- function(value,
                           signif = 4L) {

  stopifnot(is.numeric(value),
            all.equal(signif, as.integer(signif)))

  # the number is rounded first, as rounding can add an integer digit:
  # 9.996 with 3 significant figures is 10.0
  magnitude <- floor(log10(abs(signif(value, signif))))

  # zero has no order of magnitude, it is formatted as a one digit number
  magnitude <- ifelse(value == 0, 0, magnitude)

  # no decimals are required for not finite or missing values
  ifelse(is.finite(value), pmax(0, signif - 1 - magnitude), 0)
}

#' Formatting a number with a given number of significant figures
#'
#' @description The function returns a character values with a number formatted
#' with the desired significant figures
#'
#' @param number the input number to be formatted
#' @param sigfig an integer with the number of desired significant figures
#'
#' @return a character value with the number formatted with the desired
#' significant figures
#'
#' @noRd
format_sigfig <- function(number, sigfig = 4L){
  stopifnot(
    is.numeric(number),
    is.integer(sigfig)
  )
sprintf("%.*f", signiftodigits(number, sigfig), number)

}

#' Escape the text among the HTML tags
#'
#' @description Characters with a meaning in markdown are escaped, except for the
#'  ones used by the HTML tags handled by \code{htmltormarkdown}.
#'
#' @param htmlstring a character value.
#'
#' @return a character value.
#'
#' @noRd
escape_untagged <- function(htmlstring) {
  tags <- "</?(h4|h5|ul|li|b|i|br)>|<sub>n</sub>|<sup>2</sup>"
  position <- gregexpr(tags, htmlstring)

  text <- regmatches(htmlstring, position, invert = TRUE)[[1]]
  text <- gsub("([\\\\`*_$@#\\[\\]{}<>~^|\"'])", "\\\\\\1", text, perl = TRUE)
  # dashes and dots would be merged in a single symbol
  text <- gsub("(?<=-)-", "\\\\-", text, perl = TRUE)
  text <- gsub("(?<=\\.)\\.", "\\\\.", text, perl = TRUE)

  paste0(text, c(regmatches(htmlstring, position)[[1]], ""), collapse = "")
}

#' Conversion of an HTML formatted string to a RMarkdown string
#'
#' @description The function substitutes some common HTML tag to their
#'  RMarkdown counterparts. Handled HTML tags are \code{<h4></h4>},
#'  \code{<h5></h5>}, \code{<ul></ul>}, \code{<li></li>}, \code{<b></b>},
#'  \code{<i></i>} and \code{</br>}.
#'
#' @param htmlstring the HTML string to be converted.
#'
#' @return a string with the HTML tags replaced by their RMarkdown counterparts.
#'
#' @noRd
htmltormarkdown <- function(htmlstring){

  stopifnot(
    !is.null(htmlstring)
  )

  if (is.na(htmlstring)) {

    NA

  } else {

  # the other texts, such as the names provided by the user, are printed as they are
  escape_untagged(htmlstring) |>
    (\(x) gsub("<h4>", "\n###", x) )() |>
    (\(x) gsub(" </h4>", "  \n" , x) )() |>
    (\(x) gsub("<h5>", "\n####", x) )() |>
    (\(x) gsub("</h5>", "  \n", x) )() |>
    (\(x) gsub("<ul>", "\n", x) )() |>
    (\(x) gsub("</ul>", "  \n", x) )() |>
    (\(x) gsub("<li>", "\n  *", x) )() |>
    (\(x) gsub("</li>", "", x) )() |>
    (\(x) gsub("\u03b1", "$\\\\alpha$", x) )() |>
    (\(x) gsub("\u03bd", "$\\\\nu$", x) )() |>
    (\(x) gsub("\u21e8", "\n $\\\\Rightarrow$", x) )() |>
    (\(x) gsub("\u00b1", "$\\\\pm$", x) )() |>
    (\(x) gsub("R\u00B2", "$\\\\mathrm{R}^2$", x) )() |>
    (\(x) gsub("\u2264", "$\\\\leq$", x) )() |>
    (\(x) gsub("\u2260", "$\\\\neq$", x) )() |>
    (\(x) gsub("<b>", "**", x) )() |>
    (\(x) gsub("</b>", "**", x) )() |>
    (\(x) gsub("<i>", "_", x) )() |>
    (\(x) gsub("</i>", "_", x) )() |>
    (\(x) gsub("</br>", "  \n ", x) )() |>
    (\(x) gsub("E<sub>n</sub>", "$E_n$", x) )() |>
    (\(x) gsub("\u03C7<sup>2</sup>", "$\\\\chi^2$", x) )() |>
    (\(x) gsub("\u03C7\u00B2", "$\\\\chi^2$", x) )()
  }
}

#' {\%notin\%} operator
#'
#' @description The \code{\%notin\%} operator returns the opposite result of the
#'  \code{\%in\%} operator.
#'
#' @noRd
`%notin%` = Negate(`%in%`)

#' Text output with the results of a test
#'
#' @description The body of a {bslib} card is a flex container: without the
#'  \code{div}, each part of a sentence with a tag, such as \code{<i>p</i>},
#'  is shown on its own line.
#'
#' @param outputId the id of the output.
#'
#' @return a \code{div} with an \code{htmlOutput}.
#'
#' @noRd
#' @import shiny
result_text <- function(outputId) {
  tags$div(htmlOutput(outputId))
}

#' Bslib card with help tips
#'
#' @description The function provides a {bslib} card with help text.
#' The help text is stored in Rmarkwdown file placed into the \code{/inst/rmd}
#' package folder.
#'
#' @param card_title the title of the card. Default is "Help".
#' @param rmdfile the name of the Rmarkdown file with the help instructions.
#' The file must be placed in the \code{/inst/rmd} folder of the package.
#' @param rmdpackage the package name.
#'
#' @return a {bslib} card with the help text.
#'
#' @noRd
#' @importFrom bslib card card_header card_body
#' @importFrom shiny icon
help_card <- function(card_title,
                      rmdfile,
                      rmdpackage) {

  rmdpath <- parse(text = sprintf("system.file('rmd', '%s', package = '%s')",
                                  rmdfile, rmdpackage)) |>
    eval()

  bslib::card(
    bslib::card_header(icon("hammer"), card_title),
    bslib::card_body(
      includeMarkdown(rmdpath)
      )
    )

}

#' Bslib accordion with help tips
#'
#' @description The function provides a {bslib} accordion with help text
#' arranged on three panels.
#' The help text is stored in Rmarkwdown files placed into the \code{/inst/rmd}
#' package folder.
#'
#' @param id the id of the accordion: it must be different for each accordion of the page.
#' @param todotitle the title for the first panel.
#' @param tipstitle the title for the second panel.
#' @param togettitle the title for the third panel.
#' @param todofile the name of the Rmarkdown file with the help instructions.
#' @param tipsfile the name of the Rmarkdown file with the help instructions.
#' @param togetfile the name of the Rmarkdown file with the help instructions.
#'
#' @details Files must be placed in the \code{/inst/rmd} folder of the package.
#'
#' @return a {bslib} accordion with three panels.
#'
#' @noRd
#' @importFrom bslib accordion accordion_panel
#' @importFrom shiny icon includeMarkdown
help_accordion <- function(id,
                           todotitle,
                           tipstitle,
                           togettitle,
                           todofile,
                           tipsfile,
                           togetfile) {

  bslib::accordion(
    id = id,
    open = "todo",
    bslib::accordion_panel(icon = shiny::icon("hammer"),
                    title = todotitle,
                    value = "todo",
                    shiny::includeMarkdown(app_sys("rmd", todofile))),
    bslib::accordion_panel(icon = shiny::icon("lightbulb"),
                    title = tipstitle,
                    value = "tips",
                    shiny::includeMarkdown(app_sys("rmd", tipsfile))),
    bslib::accordion_panel(icon = shiny::icon("vials"),
                    title = togettitle,
                    value = "toget",
                    shiny::includeMarkdown(app_sys("rmd", togetfile)))
  )

}

#' Version of the installed package
#'
#' @description The function returns the version of the package that is actually
#' running. Neither the internet connection nor external services are required.
#'
#' @return a character value, such as "v1.2.1".
#'
#' @noRd
#' @importFrom utils packageName packageVersion
app_version <- function() {
  paste0("v", utils::packageVersion(utils::packageName()))
}

#' Reason why the statistical tests can't be performed
#'
#' @param data a \code{data.frame} with the measured values. Removed values are
#'  identified by the column \code{outlier}, groups by the column \code{group}:
#'  both of them are optional.
#' @param minval the minimum number of values for each group.
#' @param response the name of the column with the measured values.
#' @param purpose what can't be done, to be included in the message.
#'
#' @return a character value with a message for the user or \code{NULL} if the
#'  tests can be performed. Groups whose values were all removed are considered.
#'
#' @noRd
test_problem <- function(data,
                         minval,
                         response = "response",
                         purpose = "eseguire i test") {
  removed <- if ("outlier" %in% names(data)) data$outlier else rep(FALSE, nrow(data))
  group <- if ("group" %in% names(data)) data$group else rep("", nrow(data))
  groups <- split(data[[response]][!removed], droplevels(as.factor(group))[!removed])

  # equal values, apart from the rounding of the calculations. The limit depends
  # on the values, as small numbers are not necessarily equal
  is_constant <- function(x) diff(range(x)) <= 1e-13 * max(abs(x))

  if (length(groups) == 0 || any(lengths(groups) < minval)) {
    sprintf("%s per poter %s",
            ifelse(minval == 1, "Serve almeno un valore",
                   sprintf("Servono almeno %s valori", minval)),
            purpose)
  } else if (minval > 1 && any(vapply(groups, is_constant, logical(1)))) {
    sprintf("%s sono tutti uguali: non \u00E8 possibile %s",
            ifelse(length(groups) == 1, "I valori", "I valori di almeno un gruppo"),
            purpose)
  }
}

#' Removed points of a saved analyte
#'
#' @param result the results stored for the analyte.
#'
#' @return the row indexes of the removed points or \code{NULL} if the results
#'  have not been saved.
#'
#' @noRd
removed_points <- function(result) {
  if (isTRUE(result$saved)) which(result$data$rimosso == "s\u00EC")
}
