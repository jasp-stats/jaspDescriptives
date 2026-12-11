context("Library: The Datasaurus Dozen (Long)")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Descriptives results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "The Datasaurus Dozen (Long).jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspDescriptives::Descriptives(
          data = NULL,
          version = "0.98.1",
          formula =  ~ y + x,
          correlationPlots = TRUE,
          maximum = FALSE,
          meanCiMethod = "normalModel",
          minimum = FALSE,
          paretoPlotRuleCi = 0.95,
          scatterPlotRegressionLineType = "smooth",
          splitBy = ~ dataset))

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_away"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_away")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_bullseye"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_bullseye")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_circle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_circle")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_dino"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-4_dino")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_dots"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-5_dots")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_h_lines"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-6_h_lines")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_high_lines"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-7_high_lines")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_slant_down"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-8_slant_down")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_slant_up"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-9_slant_up")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_star"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-10_star")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_v_lines"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-11_v_lines")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_wide_lines"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-12_wide_lines")

  plotName <- results[["results"]][["matrixPlot"]][["collection"]][["matrixPlot_x_shape"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-13_x_shape")

  snapshotTableNode <- results[["results"]][["stats"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "stats")

})

