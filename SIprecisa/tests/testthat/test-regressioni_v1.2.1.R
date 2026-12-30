# Regression test for the defect fixed in v1.2.1: the points of the report plots
# were moved at random also along the vertical axis.
test_that("the points of the report plots are drawn at their value", {
  # no Rplots.pdf in the folder of the tests
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  mydata <- data.table::data.table(
    misura1 = c(29.9, 11.4, 25.3, 16.5, 21.1, 40.2),
    misura2 = c(28.1, 12.6, 25.9, 14.8, 23.4, 33.3),
    rimosso = c(rep("no", 5), "s\u00EC")
  )
  rel_diff <- 100 * (mydata$misura1 - mydata$misura2) /
    ((mydata$misura1 + mydata$misura2) / 2)

  riprec <- function(refvalue) {
    ggboxplot_riprec(mydata, "misura1", refvalue = refvalue, refuncertainty = 0,
                     conflevel = 0.95, udm = "mg/L")
  }
  plots <- list(
    "riprec" = list(plot = riprec(0), values = mydata$misura1),
    # the boxplot is the first of the two panels
    "riprec, reference value" = list(plot = riprec(20)[[1]], values = mydata$misura1),
    "rip" = list(plot = ggboxplot_rip(mydata, "misura1", "misura2", udm = "mg/L")[[1]],
                 values = rel_diff)
  )

  for (i in names(plots)) {
    # the second layer has the points
    drawn <- ggplot2::layer_data(plots[[i]]$plot, 2)
    removed <- drawn$colour == "#999999"
    # a point out of the limits of the axis would be missing
    expect_equal(sort(drawn$y[!removed]), sort(plots[[i]]$values[1:5]), info = i)
    expect_equal(drawn$y[removed], plots[[i]]$values[6], info = i)
    # they are still spread along the horizontal axis
    expect_gt(length(unique(drawn$x)), 1)
  }
})
