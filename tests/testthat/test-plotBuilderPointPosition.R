context("Plot Builder: position of the individual data points")

# jasp-stats/jasp-issues#4760: the default jitter moved every point away from its
# observed value, also on scatter plots.

pointTab <- function(dodge = 0.8, jitterWidth = 0.3, jitterHeight = 0) {
  list(pointDodgePlotBuilder = dodge, jitterwPlotBuilder = jitterWidth, jitterhPlotBuilder = jitterHeight,
       pointsizePlotBuilder = 3, alphaPlotBuilder = 0.5, whiteBorder = FALSE,
       blackOutlineDataPoint = FALSE, emptyCircles = FALSE, pointShapeVariable = "")
}

pointPositionClass <- function(tab, xIsContinuous)
  class(jaspDescriptives:::.plotBuilderPointPosition(tab, xIsContinuous))[1]

test_that("a continuous x is neither dodged nor jittered sideways", {
  expect_identical(pointPositionClass(pointTab(), TRUE), "PositionIdentity")
  expect_identical(pointPositionClass(pointTab(jitterHeight = 0.1), TRUE), "PositionJitter")
})

test_that("the jitter fields also apply without dodge", {
  expect_identical(pointPositionClass(pointTab(dodge = 0), FALSE), "PositionJitter")
  expect_identical(pointPositionClass(pointTab(dodge = 0, jitterWidth = 0), FALSE), "PositionIdentity")
  expect_identical(pointPositionClass(pointTab(jitterWidth = 0), FALSE), "PositionDodge")
  expect_identical(pointPositionClass(pointTab(), FALSE), "PositionJitterdodge")
})

test_that("default points of a scatter plot are drawn at their observed values", {
  set.seed(1)
  df <- data.frame(x = runif(40), y = round(runif(40, 0.16, 0.82), 2), g = factor(rep(c("a", "b"), 20)))
  p  <- tidyplots::tidyplot(df, x = x, y = y, color = g)
  p  <- jaspDescriptives:::.create_point_layer_func(pointTab(), xIsContinuous = TRUE)(p)

  isPoint <- vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1))
  expect_equal(sum(isPoint), 1)

  built <- ggplot2::layer_data(p, which(isPoint))
  expect_equal(built$x, df$x)
  expect_equal(built$y, df$y)
})
