context("Library: Sleep")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("Descriptives results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Sleep.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspDescriptives::Descriptives(
          data = NULL,
          version = "0.98.1",
          formula =  ~ extra,
          boxPlot = TRUE,
          boxPlotColourPalette = TRUE,
          boxPlotJitter = TRUE,
          boxPlotViolin = TRUE,
          meanCiMethod = "normalModel",
          paretoPlotRuleCi = 0.95,
          scatterPlotRegressionLineType = "smooth",
          splitBy = ~ group))

  plotName <- results[["results"]][["boxPlot"]][["collection"]][["boxPlot_extra"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_extra")

  snapshotTableNode <- results[["results"]][["stats"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "stats")

})

