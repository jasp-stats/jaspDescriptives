context("Library: The Datasaurus Dozen (Wide)")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Descriptives (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "The Datasaurus Dozen (Wide).jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspDescriptives::Descriptives(
          data = NULL,
          version = "0.98.1",
          formula =  ~ dino_y + dino_x,
          correlationPlots = TRUE,
          meanCiMethod = "normalModel",
          paretoPlotRuleCi = 0.95,
          scatterPlotRegressionLineType = "smooth"))

  plotName <- results[["results"]][["matrixPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_correlation-plot")

  table <- results[["results"]][["stats"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("sf:4;dp:3", "number", 99.4872, 47.8322528169014, "sf:4;dp:3",
     "number", 2.9487, 0, 26.9354034869391, 142, "dino_y", "sf:4;dp:3",
     "number", 98.2051, 54.2632732394366, "sf:4;dp:3", "number",
     22.3077, 0, 16.7651420391168, 142, "dino_x"))

})

test_that("Descriptives (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "The Datasaurus Dozen (Wide).jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspDescriptives::Descriptives(
          data = NULL,
          version = "0.98.1",
          formula =  ~ bullseye_y + bullseye_x,
          correlationPlots = TRUE,
          maximum = FALSE,
          meanCiMethod = "normalModel",
          minimum = FALSE,
          paretoPlotRuleCi = 0.95,
          scatterPlotRegressionLineType = "smooth"))

  plotName <- results[["results"]][["matrixPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_correlation-plot")

  table <- results[["results"]][["stats"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(47.8308231553028, 0, 26.9357266899188, 142, "bullseye_y", 54.2687300223239,
     0, 16.7692394933869, 142, "bullseye_x"))

})

