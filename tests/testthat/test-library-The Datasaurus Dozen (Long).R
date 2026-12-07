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

  table <- results[["results"]][["stats"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("away", 47.8347206249462, 0, 26.9397434192626, 142, "y", "bullseye",
     47.8308231553028, 0, 26.9357266899188, 142, "y", "circle", 47.8377172671831,
     0, 26.9300360877587, 142, "y", "dino", 47.8322528169014, 0,
     26.9354034869391, 142, "y", "dots", 47.8398292090141, 0, 26.9301915185335,
     142, "y", "h_lines", 47.830251913662, 0, 26.939876220438, 142,
     "y", "high_lines", 47.8354502040141, 0, 26.939997961411, 142,
     "y", "slant_down", 47.8358963309831, 0, 26.936104931603, 142,
     "y", "slant_up", 47.8314956521127, 0, 26.9386080708489, 142,
     "y", "star", 47.8395452252817, 0, 26.9302746880479, 142, "y",
     "v_lines", 47.8369879884014, 0, 26.9376838069921, 142, "y",
     "wide_lines", 47.8316019879718, 0, 26.9379019277318, 142, "y",
     "x_shape", 47.8397172793803, 0, 26.9300016870731, 142, "y",
     "away", 54.2660997842254, 0, 16.7698249539943, 142, "x", "bullseye",
     54.2687300223239, 0, 16.7692394933869, 142, "x", "circle", 54.2673197059155,
     0, 16.760012659826, 142, "x", "dino", 54.2632732394366, 0, 16.7651420391168,
     142, "x", "dots", 54.2603034516197, 0, 16.7677354884875, 142,
     "x", "h_lines", 54.2614417830986, 0, 16.765897903897, 142, "x",
     "high_lines", 54.268805279507, 0, 16.7667040159348, 142, "x",
     "slant_down", 54.2678488235915, 0, 16.7667589477298, 142, "x",
     "slant_up", 54.2658817853521, 0, 16.7688526707182, 142, "x",
     "star", 54.2673411047183, 0, 16.768959216251, 142, "x", "v_lines",
     54.2699272309155, 0, 16.7699586113254, 142, "x", "wide_lines",
     54.2669163011268, 0, 16.7699996175265, 142, "x", "x_shape",
     54.2601503341549, 0, 16.7699576955075, 142, "x"))

})

