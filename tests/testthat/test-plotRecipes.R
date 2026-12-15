test_that("small descriptives plot builders materialize from recipes", {
  recipes <- list(
    boxplot = jaspGraphs::createJaspPlotRecipe(
      "jaspDescriptives:::.plotBoxDescriptives",
      list(
        y = c(1:9, 30, 2:11),
        yIndexToActual = as.character(seq_len(20)),
        group = factor(rep(c("a", "b"), each = 10)),
        xlab = "Group",
        boxWidth = 0.4,
        vioWidth = 0.6,
        variable = "Value",
        quantilesType = 7L,
        boxPlotColourPalette = FALSE,
        colorPalette = "colorblind",
        boxPlotViolin = TRUE,
        boxPlotBoxPlot = TRUE,
        boxPlotJitter = TRUE,
        boxPlotOutlierLabel = TRUE
      )
    ),
    interval = jaspGraphs::createJaspPlotRecipe(
      "jaspDescriptives:::.plotIntervalDescriptives",
      list(y = c(1, 2, 3, 4), group = factor(c("a", "a", "b", "b")), xName = "Group", yName = "Value")
    ),
    dot = jaspGraphs::createJaspPlotRecipe(
      "jaspDescriptives:::.plotDotDescriptives",
      list(x = c(1, 2, 2, 3), variableName = "Value", variableType = "scale")
    ),
    heatmap = jaspGraphs::createJaspPlotRecipe(
      "jaspDescriptives:::.plotHeatmapDescriptives",
      list(
        data = data.frame(
          horizontal = factor(c("a", "b")),
          vertical = factor(c("x", "y")),
          value = c(1, 2),
          label = c(1, 2)
        ),
        axesNames = c("Horizontal", "Vertical"),
        tileRatio = 1,
        displayValue = TRUE,
        valueTextSize = 1,
        palette = "colorblind",
        showLegend = TRUE
      )
    ),
    likert = jaspGraphs::createJaspPlotRecipe(
      "jaspDescriptives:::.plotLikertDescriptives",
      list(
        dataset = data.frame(
          item1 = factor(c("low", "middle", "high"), levels = c("low", "middle", "high")),
          item2 = factor(c("middle", "high", "high"), levels = c("low", "middle", "high"))
        ),
        fontSize = "medium"
      )
    ),
    categoricalDensity = jaspGraphs::createJaspPlotRecipe(
      "jaspDescriptives:::.plotCategoricalDensityDescriptives",
      list(
        data = data.frame(variable = factor(c("a", "a", "b"))),
        xName = "Category",
        groupingName = "",
        categoricalType = "count",
        palette = "colorblind"
      )
    )
  )

  plots <- lapply(recipes, jaspGraphs::materializeJaspPlotRecipe)
  expect_true(all(vapply(plots, ggplot2::is_ggplot, logical(1L))))
})

test_that("correlation matrix redraws as facets with independent histogram axes", {
  recipe <- jaspGraphs::createJaspPlotRecipe(
    "jaspDescriptives:::.plotCorrelationMatrixDescriptives",
    list(
      dataset = data.frame(x = c(1, 2, 3, 4, NA), y = c(2, 1, 4, 3, 5)),
      variables = c("x", "y"),
      errors = c("", ""),
      displayDensity = TRUE,
      rugs = FALSE,
      binWidthType = "sturges",
      numberOfBins = 10L
    )
  )

  plot <- jaspGraphs::materializeJaspPlotRecipe(unserialize(serialize(recipe, NULL)))
  expect_true(ggplot2::is_ggplot(plot))
  expect_s3_class(plot$facet, "FacetGrid2")
  expect_identical(jaspGraphs::plotEditingOptions(plot)$errorType, "validationError")

  built <- ggplot2::ggplot_build(plot)
  panels <- built$layout$panel_params
  expect_equal(panels[[2L]]$x.range, panels[[4L]]$x.range)
  expect_false(identical(panels[[1L]]$y.range, panels[[2L]]$y.range))
  pointLayer <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1L)))
  points <- built$data[[pointLayer]]
  expect_equal(points$x, c(2, 1, 4, 3))
  expect_equal(points$y, 1:4)
  expect_true(all(as.integer(points$PANEL) == 2L))

  recipe$args$errors <- c("No data for x", "No data for y")
  empty <- ggplot2::ggplot_build(jaspGraphs::materializeJaspPlotRecipe(recipe))
  expect_setequal(empty$data[[1L]]$label, recipe$args$errors)
})
plotTestContainer <- function(...) {
  container <- new.env(parent = emptyenv())
  container$dependOn <- function(...) NULL
  container$addCitation <- function(...) NULL
  container
}

test_that("Flexplot stores a reproducible recipe for a faceted plot", {
  testthat::local_mocked_bindings(createJaspPlot = plotTestContainer, .package = "jaspDescriptives")
  options <- jaspTools::analysisOptions("flexplot")
  options$dependent <- "Test score"
  options$variables <- "Time index"
  options$paneledVars <- "Panel group"
  options$type <- "Regression"
  options$palette <- "Nature"
  data <- data.frame("Test score" = rep(1:10, 4L) + sin(1:40), "Time index" = rep(1:10, 4L),
                     "Panel group" = factor(rep(c("A", "B"), each = 20L)), check.names = FALSE)

  withr::local_seed(12)
  results <- new.env(parent = emptyenv())
  jaspDescriptives::flexplotInternal(results, data, options)
  recipe <- results$flex_Plot$plotObject
  expect_s3_class(recipe, "jaspPlotRecipe")
  recipe <- unserialize(serialize(recipe, NULL))
  rng <- .Random.seed
  plot <- jaspGraphs::materializeJaspPlotRecipe(recipe)
  layers <- ggplot2::ggplot_build(plot)$data
  expect_equal(layers, ggplot2::ggplot_build(jaspGraphs::materializeJaspPlotRecipe(recipe))$data)
  expect_identical(.Random.seed, rng)
  expect_identical(plot$labels$y, "Test score")
})

test_that("Raincloud recipes retain only the observations for their own variable", {
  testthat::local_mocked_bindings(createJaspPlot = plotTestContainer,
                                 createJaspContainer = plotTestContainer, .package = "jaspDescriptives")
  options <- jaspTools::analysisOptions("raincloudPlots")
  options$dependentVariables <- c("score", "other")
  options$primaryFactor <- "group"
  options$jitter <- TRUE
  data <- data.frame(score = c(NA, 2:16), other = c(1:15, NA), group = factor(rep(c("A", "B"), each = 8L)))

  dataInfo <- jaspDescriptives:::.rainDataInfo(jaspDescriptives:::.rainReadData(data, options), options)
  results <- new.env(parent = emptyenv())
  jaspDescriptives:::.rainCreatePlots(results, dataInfo, options, ready = TRUE)
  recipe <- results$containerRaincloudPlots$score$plotObject
  expect_s3_class(recipe, "jaspPlotRecipe")
  expect_identical(recipe$args$dataInfo$dataset$score, 2:16)
  expect_false("other" %in% names(recipe$args$dataInfo$dataset))
  recipe <- unserialize(serialize(recipe, NULL))
  layers <- ggplot2::ggplot_build(jaspGraphs::materializeJaspPlotRecipe(recipe))$data
  expect_equal(layers, ggplot2::ggplot_build(jaspGraphs::materializeJaspPlotRecipe(recipe))$data)
})
