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

  snapshotTableNode <- results[["results"]][["stats"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-stats")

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

  snapshotTableNode <- results[["results"]][["stats"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-stats")

})

