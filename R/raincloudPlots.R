#
# Copyright (C) 2013-2024 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#



# Main function: raincloudPlots() ----
raincloudPlotsInternal <- function(jaspResults, dataset, options) {
  ready    <- (length(options[["dependentVariables"]]) > 0) &&
    (options[["observationId"]] == "" ||
       (options[["observationId"]] != "" && options[["primaryFactor"]] != ""))
  dataset  <- .rainReadData(dataset, options)
  dataInfo <- .rainDataInfo(dataset, options)
  .rainCreatePlots( jaspResults, dataInfo, options, ready)
  .rainCreateTables(jaspResults, dataInfo, options, ready)
}  # End raincloudPlots()



# .rainReadData() ----
.rainReadData <- function(dataset, options) {

  if (!is.null(dataset)) {

    datasetInProgress <- dataset

    # Step 2: Create columns with consistent names; if no input then assign default
    # this is only safe with column encoding enabled
    datasetInProgress[["primaryFactor"]]   <- .rainDataColumn(datasetInProgress,  options[["primaryFactor"]])
    datasetInProgress[["secondaryFactor"]] <- .rainDataColumn(datasetInProgress,  options[["secondaryFactor"]])
    datasetInProgress[["covariate"]]       <- .rainDataColumn(datasetInProgress,  options[["covariate"]])
    datasetInProgress[["observationId"]]   <- .rainDataColumn(datasetInProgress,  options[["observationId"]])

    output <- datasetInProgress

  } else {

    # Step 1: Read in all variables that are given by JASP; if no input, then nothing is read in
    datasetInProgress <- jaspBase::readDataSetByVariableTypes(options, c("dependentVariables", "primaryFactor", "secondaryFactor", "covariate", "observationId"))

    # Step 2: Create columns with consistent names; if no input then assign default
    datasetInProgress[["primaryFactor"]]   <- .rainDataColumn(datasetInProgress,  options[["primaryFactor"]])
    datasetInProgress[["secondaryFactor"]] <- .rainDataColumn(datasetInProgress,  options[["secondaryFactor"]])
    datasetInProgress[["covariate"]]       <- .rainDataColumn(datasetInProgress,  options[["covariate"]])
    datasetInProgress[["observationId"]]   <- .rainDataColumn(datasetInProgress,  options[["observationId"]])

    output <- datasetInProgress

  }

  return(output)
} # End .rainReadData()



# .rainDataColumn() ----
.rainDataColumn <- function(inputDataset, inputOption) {
  output <- if (inputOption != "") {
    inputDataset[[inputOption]]
  } else {
      as.factor(rep("none", nrow(inputDataset)))
  }
  return(output)
}  # End .rainDataColumn()



# .rainDataInfo() ----
.rainDataInfo <- function(dataset, options) {

  originalN <- nrow(dataset)

  # First, remove rows where factor columns (not dependent variables) have missing values
  # These are required for proper plot positioning
  factorCols <- c("primaryFactor", "secondaryFactor", "covariate", "observationId")
  factorCols <- factorCols[factorCols %in% names(dataset)]

  if (length(factorCols) > 0) {
    # Create complete cases for factor columns only
    completeRows <- complete.cases(dataset[, factorCols, drop = FALSE])
    nAfterFactorFilter <- sum(completeRows)
    dataset <- dataset[completeRows, ]
  } else {
    nAfterFactorFilter <- originalN
  }

  numberOfExclusionsFactor <- originalN - nAfterFactorFilter
  sampleSize <- nAfterFactorFilter

  # Calculate per-variable exclusions and meanInterval
  # For each dependent variable, we need to filter separately
  numberOfExclusionsPerVariable <- list()

  # Calculate meanInterval
  if (options[["meanInterval"]] || options[["meanIntervalCustom"]]) {
    intervalBounds <- list()
    for (dependentVariable in options[["dependentVariables"]]) {
      # Filter to complete cases for this specific dependent variable
      varComplete <- complete.cases(dataset[[dependentVariable]])
      varDataset <- dataset[varComplete, ]
      nExcluded <- sum(!varComplete)
      numberOfExclusionsPerVariable[[dependentVariable]] <- nExcluded

      intervalBounds[[dependentVariable]] <- .rainMeanInterval(varDataset, options, dependentVariable)
    }
  } else {
    intervalBounds <- NULL
    # Still calculate exclusions for each variable even without interval
    for (dependentVariable in options[["dependentVariables"]]) {
      varComplete <- complete.cases(dataset[[dependentVariable]])
      numberOfExclusionsPerVariable[[dependentVariable]] <- sum(!varComplete)
    }
  }

  # Total exclusions reported is just from factor columns (required for all plots)
  # Per-variable exclusions are tracked separately for table footnotes
  numberOfExclusions <- numberOfExclusionsFactor

  output <- list(
    dataset            = dataset,
    sampleSize         = sampleSize,
    numberOfExclusions = numberOfExclusions,
    numberOfExclusionsPerVariable = numberOfExclusionsPerVariable,
    intervalBounds     = intervalBounds
  )
  return(output)
}  # End .rainDataInfo()

.determineFactorType <- function(dataset, thisPredictor) {
  # Function to determine if a factor is between or within subjects
  # Get unique values of the factor within each ID
  uniqueIDs <- tapply(dataset[[thisPredictor]], dataset[["observationId"]], function(x) length(unique(x)))
  return(any(uniqueIDs > 1))
}

# .rainMeanInterval() ----
.rainMeanInterval <- function(dataset, options, inputVariable) {

  infoFactorCombinations <- .rainInfoFactorCombinations(dataset, options)
  uniqueCombis           <- infoFactorCombinations$uniqueCombis
  predictors <- if (options[["secondaryFactor"]] != "") c("primaryFactor", "secondaryFactor") else "primaryFactor"

  output <- list(lowerBound = c(), upperBound = c(), successfulComputation = FALSE, se = c(), sd = c())

  if (options[["meanIntervalCustom"]]) {
    if (options[["numberOfClouds"]] == nrow(uniqueCombis)) {
      output$lowerBound <- options[["customizationTable"]][[2]]$values
      output$upperBound <- options[["customizationTable"]][[3]]$values
      output$successfulComputation <- TRUE
    } else {
      # successfulComputation remains FALSE
    }
    return(output)
  }

  # Loop through each cell of the design...
  for (cloudNumber in 1:nrow(uniqueCombis)) {
    primaryLevel   <- as.character(uniqueCombis$primaryFactor[cloudNumber])    # as.character() ensures that it also works
    secondaryLevel <- as.character(uniqueCombis$secondaryFactor[cloudNumber])  # for numeric factor levels
    currentCell    <- dataset[dataset$primaryFactor == primaryLevel & dataset$secondaryFactor == secondaryLevel, ][[inputVariable]]

    if (options[["observationId"]] != "") {
      isWithinPredictor <- sapply(predictors, function(predictor) {.determineFactorType(dataset, predictor)})
    } else {
      isWithinPredictor <- FALSE
    }

    if (all(!isWithinPredictor)) {
      summaryStat <- jaspTTests::.summarySE(as.data.frame(dataset),
                                            measurevar = inputVariable,
                                            groupvars = predictors,
                                            conf.interval = options[["meanCiWidth"]],
                                            na.rm = TRUE,
                                            .drop = FALSE,
                                            errorBarType = options[["meanIntervalOption"]],
                                            dependentName = inputVariable,
                                            subjectName = NULL)
    } else if (any(isWithinPredictor)) {
      summaryStat <- jaspTTests::.summarySEwithin(as.data.frame(dataset), measurevar = inputVariable,
                                                  betweenvars = predictors[!isWithinPredictor],
                                                  withinvars = predictors[isWithinPredictor],
                                                  idvar = "observationId",
                                                  conf.interval = options[["meanCiWidth"]],
                                                  na.rm=TRUE,
                                                  .drop = FALSE,
                                                  errorBarType = options[["meanIntervalOption"]],
                                                  usePooledSE = TRUE,
                                                  dependentName = "observationId",
                                                  subjectName = inputVariable)
    }

    if (options[["secondaryFactor"]] == "") {
      selectRow <- summaryStat[["primaryFactor"]] == primaryLevel
    } else {
      selectRow <- ((summaryStat[["primaryFactor"]] == primaryLevel) & (summaryStat[["secondaryFactor"]] == secondaryLevel))
    }

    if (options[["meanIntervalOption"]] == "sd") {
      summaryStat[["ciLower"]][selectRow] <- summaryStat[[inputVariable]][selectRow] - summaryStat[["sd"]][selectRow]
      summaryStat[["ciUpper"]][selectRow] <- summaryStat[[inputVariable]][selectRow] + summaryStat[["sd"]][selectRow]
    }

    output$lowerBound[cloudNumber] <- summaryStat[["ciLower"]][selectRow]
    output$upperBound[cloudNumber] <- summaryStat[["ciUpper"]][selectRow]
    output$sd[cloudNumber] <- summaryStat[["sd"]][selectRow]
    output$se[cloudNumber] <- summaryStat[["se"]][selectRow]
    output$successfulComputation <- TRUE
  }

  return(output)
}  # End .rainMeanInterval()



# .rainCreatePlots() ----
# Creates a container with a plot for each options[["dependentVariables"]] - if none then placeholder
.rainCreatePlots <- function(jaspResults, dataInfo, options, ready) {

  # Create container in jaspResults
  if (is.null(jaspResults[["containerRaincloudPlots"]])) {

    jaspResults[["containerRaincloudPlots"]] <- createJaspContainer(title = gettext("Raincloud Plots"))
    jaspResults[["containerRaincloudPlots"]]$dependOn(
      c(
        "primaryFactor", "secondaryFactor", "covariate", "observationId",  # VariablesForm

        "colorPalette", "colorAnyway", "showLegend", # General Settings
        "covariatePalette",
        "horizontal",

        "vioNudge",        "boxNudge",        "pointNudge",  # Cloud Elements
        "vioHeight",       "boxWidth",        "pointSpread",
        "vioSmoothing",    "boxPadding",      "pointSize",
        "vioOpacity",      "boxOpacity",      "pointOpacity",
        "vioOutline",      "boxOutline",      "jitter",
        "vioOutlineWidth", "boxOutlineWidth",
        "observationIdLineOpacity", "observationIdLineWidth",

        "customAxisLimits",     "lowerAxisLimit",  "upperAxisLimit",  # Axes, Legend, Caption, Plot size
        "showCaption",
        "widthPlot", "heightPlot",

        "customSides",  # Advanced
        "mean", "meanPosition", "meanSize", "meanLines", "meanLinesWidth", "meanLinesOpacity"
      )
    )
  }  # End create container

  # Access through container object
  container <- jaspResults[["containerRaincloudPlots"]]

  # Placeholder plot, if no dependentVariables
  if (!ready) {
    container[["placeholder"]] <- createJaspPlot(title = "", dependencies = c("dependentVariables"))
    return()
  }

  # Plot for each dependentVariable
  for (variable in options[["dependentVariables"]]) {

    # If plot for variable already exists, we can skip recalculating plot
    if (!is.null(container[[variable]])) next

    variablePlot <- createJaspPlot(title = variable, width = options[["widthPlot"]], height = options[["heightPlot"]])
    variablePlot$dependOn(optionContainsValue = list(dependentVariables = variable))  # Depends on respective variable

    plotData <- dataInfo
    columns <- unique(c(variable, "primaryFactor", "secondaryFactor", "covariate", "observationId"))
    plotData$dataset <- dataInfo$dataset[complete.cases(dataInfo$dataset[[variable]]), columns, drop = FALSE]
    plotData$numberOfExclusionsPerVariable <- dataInfo$numberOfExclusionsPerVariable[variable]
    plotData$intervalBounds <- dataInfo$intervalBounds[variable]
    variablePlot[["plotObject"]] <- jaspGraphs::createJaspPlotRecipe(
      fun = .rainFillPlot,
      args = list(dataInfo = plotData, options = options, inputVariable = variable)
    )

    container[[variable]] <- variablePlot
  }  # End of for loop

}  # End .rainCreatePlots()



# .rainFillPlot() ----
# Fills each inputPlot from .rainCreatePlots() with ggplot + palettes + geom_rain() + theme
.rainFillPlot <- function(dataInfo, options, inputVariable) {

  dataset <- dataInfo$dataset

  # Ggplot() with aes()
  # old and bad approach
  # aesX     <- dataset$primaryFactor
  # aesFill  <- if(options[["secondaryFactor"]] != "") dataset$secondaryFactor else if (options[["colorAnyway"]]) aesX else NULL
  # aesColor <- if(options[["covariate"]]       != "") dataset$covariate       else if (options[["colorAnyway"]]) aesX else aesFill
  # aesArg   <- ggplot2::aes(y = .data[[inputVariable]], x = aesX, fill = aesFill, color = aesColor)
  # plotInProgress <- ggplot2::ggplot(data = dataset, mapping = aesArg)

  # new approach
  aesY     <- rlang::sym(inputVariable)
  aesX     <- rlang::sym("primaryFactor")
  aesFill  <- if (options[["secondaryFactor"]] != "") rlang::sym("secondaryFactor") else if (options[["colorAnyway"]]) aesX else NULL
  aesColor <- if (options[["covariate"]]       != "") rlang::sym("covariate")       else if (options[["colorAnyway"]]) aesX else aesFill
  aesArg   <- ggplot2::aes(y = !!aesY, x = !!aesX, fill = !!aesFill, color = !!aesColor)
  plotInProgress <- ggplot2::ggplot(data = dataset, mapping = aesArg)

  # Palettes
  palettes       <- .rainSetPalettes(dataset, options)
  plotInProgress <- plotInProgress + palettes$fill + palettes$color

  # Preparation
  infoFactorCombinations <- .rainInfoFactorCombinations(dataset, options)  # Also has color info

  if (options[["numberOfClouds"]] == .rainInfoFactorCombinations(dataset, options)$numberOfClouds &&  # Add customColors
      options[["customColors"]] &&
      options[["secondaryFactor"]] == ""  # Currently not possible with secondaryFactor because of meanLines and stuff
  ) {
    infoFactorCombinations$color <- options[["customizationTable"]][[4]]$values
  }

  getVioSides   <- .rainSetVioSides(options, dataset, infoFactorCombinations)  # Default "r" or custom orientation
  vioSides      <- getVioSides$sides
  errorVioSides <- getVioSides$error

  boxPosVec   <- .rainNudgeForEachCloud(options[["boxNudge"]], vioSides)
  boxPosition <- ggpp::position_dodge2nudge(  # boxPosition for whiskers and .rainGeomRain
    x        = boxPosVec,
    width    = 0,
    padding  = options[["boxPadding"]],
    preserve = "single"  # All boxes same width and different amounts of boxes are centered around middle
  )

  # .rainGeomRain() - workhorse function, uses ggrain::geom_rain()
  plotInProgress <- plotInProgress + .rainGeomRain(
    dataset, options, infoFactorCombinations, vioSides, boxPosition, plotInProgress
  )

  # Whiskers for boxplots
  boxDataIndex   <- if (options[["observationId"]] == "") 2 else 3
  boxData        <- ggplot2::ggplot_build(plotInProgress)$data[[boxDataIndex]]
  getWhiskers    <- .rainWhiskers(options, boxData, infoFactorCombinations, boxPosition)
  plotInProgress <- plotInProgress + getWhiskers$lowerWhiskers + getWhiskers$upperWhiskers

  # Means and Lines
  meanPosition <- if (options[["meanPosition"]] == "likeBox") {
    ggpp::position_dodge2nudge(x = boxPosVec, width = options[["boxWidth"]], preserve = "single")
  } else {
    ggpp::position_dodge2nudge(x = 0, width = 0.00000000000001, preserve = "single")
    # With the default "identity" as position, colors of meanLines would be scrambled
    # and width = 0 messes up the position of the means (same for several position_ functions I tried)
    # Thus, set very small width that the human eye will not notice.
  }
  getMeansAndLines <- .rainMeansAndLines(options, boxPosVec, aesX, aesFill, infoFactorCombinations, meanPosition)
  plotInProgress <- plotInProgress + getMeansAndLines$meanLines + getMeansAndLines$means  # Lines first so means cover
  intervalBounds <- NULL

  # Interval around mean
  intervalPosition <- if (options[["meanPosition"]] == "likeBox") meanPosition else "identity"
  useColorFromFill <- (options[["secondaryFactor"]] != "" || options[["colorAnyway"]])

  if (options[["meanInterval"]] || options[["meanIntervalCustom"]]) {
    intervalBounds <- dataInfo$intervalBounds[[inputVariable]]
      if (intervalBounds$successfulComputation) {
        lowerBound <- intervalBounds$lowerBound
        upperBound <- intervalBounds$upperBound

        if (useColorFromFill) {
          # Use after_scale(fill) for per-group colors
          meanInterval <- ggplot2::stat_summary(
            ggplot2::aes(ymin = ggplot2::after_stat(y) - (ggplot2::after_stat(y) - lowerBound),
                         ymax = ggplot2::after_stat(y) + (upperBound - ggplot2::after_stat(y)),
                         colour = ggplot2::after_scale(fill)),
            fun         = mean,
            geom        = "errorbar",
            width       = options[["boxWidth"]],
            lwd         = options[["boxOutlineWidth"]],
            position    = intervalPosition,
            show.legend = FALSE
          )
        } else {
          # Use black for no coloring
          meanInterval <- ggplot2::stat_summary(
            ggplot2::aes(ymin = ggplot2::after_stat(y) - (ggplot2::after_stat(y) - lowerBound),
                         ymax = ggplot2::after_stat(y) + (upperBound - ggplot2::after_stat(y))),
            fun         = mean,
            geom        = "errorbar",
            width       = options[["boxWidth"]],
            lwd         = options[["boxOutlineWidth"]],
            position    = intervalPosition,
            color       = "black",
            show.legend = FALSE
          )
        }
      } else {
        meanInterval <- NULL
      }
  } else {
    meanInterval <- NULL
  }
  plotInProgress <- plotInProgress + meanInterval


  # Horizontal plot?
  if (options[["horizontal"]]) plotInProgress <- plotInProgress + ggplot2::coord_flip()

  # Theme setup
  plotInProgress <- plotInProgress + jaspGraphs::geom_rangeframe() + jaspGraphs::themeJaspRaw(legend.position = "right")

  # Axes
  if (!options[["customAxisLimits"]]) {
    yBreaks <- jaspGraphs::getPrettyAxisBreaks(dataset[[inputVariable]])
    yLimits <- range(c(yBreaks, dataset[[inputVariable]], intervalBounds[["lowerBound"]], intervalBounds[["upperBound"]]))
    warningAxisLimits <- FALSE
  } else {
    yBreaks <- jaspGraphs::getPrettyAxisBreaks(c(options[["lowerAxisLimit"]], options[["upperAxisLimit"]]))
    yLimits <- range(yBreaks)
    warningAxisLimits <- min(yBreaks) > min(dataset[[inputVariable]]) || max(yBreaks) < max(dataset[[inputVariable]])
  }
  yAxis   <- ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits)

  xTitle       <- if (options[["primaryFactor"]] == "") "Total" else options[["primaryFactor"]]
  axisTitles   <- ggplot2::labs(x = xTitle, y = inputVariable)
  axisFontSize <- ggplot2::theme(
    axis.title   = ggplot2::element_text(size = 19),
    axis.text.x  = ggplot2::element_text(size = 20),  # For some reason, axis.text does not work; separate x & y needed
    axis.text.y  = ggplot2::element_text(size = 20)
  )

  noFactorBlankAxis <- if (options[["primaryFactor"]] == "") {
    if (!options[["horizontal"]]) {
      ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
    } else {
      ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
    }
  }

  plotInProgress <- plotInProgress + yAxis + axisTitles + axisFontSize + noFactorBlankAxis

  # Legend
  guideFill <- if (options[["secondaryFactor"]] == "" && isFALSE(options[["showLegend"]])) {
    "none"  # If there is just a single cloud and colorAnyway, we do not need a legend
  } else {
    ggplot2::guide_legend(
      order = 1, reverse = options[["horizontal"]], override.aes = list(alpha = 0.5, color = NA)  # NA removes points in boxes
    )
  }
  guideColor <- if (options[["covariate"]] != "") {
    if (is.factor(dataset$covariate)) {
      ggplot2::guide_legend(override.aes = list(size = 6.5))
    } else {
      ggplot2::guide_colourbar()
    }
  } else {
    # When there's no covariate but we're using after_scale(fill) for colors,
    # suppress any spurious colour legend
    "none"
  }
  guide <- ggplot2::guides(fill = guideFill, colour = guideColor)

  legendCloser <- ggplot2::theme(
    legend.box.spacing = ggplot2::unit(0, "pt"),
    legend.margin = ggplot2::margin(t = 0, r = 0, b = 0, l = 0)
  )

  legendFontSize <- ggplot2::theme(
    legend.title = ggplot2::element_text(
      size = 19,
      margin = ggplot2::margin(b = 15)  # For descenders: https://en.wikipedia.org/wiki/Descender
      ),
    legend.text = ggplot2::element_text(size = 20)
  )

  plotInProgress <- plotInProgress + guide + legendCloser + legendFontSize

  # Caption
  if (options[["showCaption"]]) {
    caption         <- .rainCaption(options, dataInfo, inputVariable, dataInfo$intervalBounds[[inputVariable]], warningAxisLimits, errorVioSides, infoFactorCombinations)
    addCaption      <- ggplot2::labs(caption = caption)
    captionPosition <- ggplot2::theme(plot.caption = ggtext::element_markdown(hjust = 0))  # Bottom left position
    plotInProgress  <- plotInProgress + addCaption + captionPosition
  }

  # Assign to inputPlot
  return(plotInProgress)
}  # End .rainFillPlot()



# .rainSetPalettes() ----
.rainSetPalettes <- function(dataset, options) {

  fillTitle <- if (options[["secondaryFactor"]] == "") options[["primaryFactor"]]else options[["secondaryFactor"]]
  paletteFill <- if (options[["secondaryFactor"]] != "" || options[["colorAnyway"]]) {

    if (options[["numberOfClouds"]] == .rainInfoFactorCombinations(dataset, options)$numberOfClouds &&
        options[["customColors"]] &&
        options[["secondaryFactor"]] == ""  # Currently not possible with secondaryFactor because of meanLines and stuff
    ) {
      ggplot2::scale_fill_manual(values = options[["customizationTable"]][[4]]$values, name = fillTitle)
    } else {
      jaspGraphs::scale_JASPfill_discrete(options[["colorPalette"]], name = fillTitle)
    }
  }

  paletteColor <- if (options[["covariate"]] != "") {
    if (is.factor(dataset$covariate)) {
      jaspGraphs::scale_JASPcolor_discrete(  options[["covariatePalette"]], name = options[["covariate"]])
    } else {
      jaspGraphs::scale_JASPcolor_continuous(options[["covariatePalette"]], name = options[["covariate"]])
    }
  } else {
    if (options[["secondaryFactor"]] != "" || options[["colorAnyway"]]) {

      if (options[["numberOfClouds"]] == .rainInfoFactorCombinations(dataset, options)$numberOfClouds &&
          options[["customColors"]] &&
          options[["secondaryFactor"]] == ""  # Currently not possible with secondaryFactor because of meanLines and stuff
      ) {
        ggplot2::scale_colour_manual(values = options[["customizationTable"]][[4]]$values)
      } else {
        jaspGraphs::scale_JASPcolor_discrete(  options[["colorPalette"]],     name = options[["secondaryFactor"]])
      }
    }
  }

  return(list(fill = paletteFill, color = paletteColor))
}  # End .rainSetPalettes()



# .rainInfoFactorCombinations() ----
# Calculates info to determine colors & geom orientation
.rainInfoFactorCombinations <- function(inputDataset, options) {
  onlyFactors    <- inputDataset[c("primaryFactor", "secondaryFactor")]

  # In the following possibleCombis <- expand.grid() secondaryFactor first because
  # then structure will match order in which ggplot accesses the clouds:
  # for each level of primaryFactor, we get the levels of secondaryFactor
  # (as opposed to: for each level of secondaryFactor, the levels of primaryFactor)
  possibleCombis <- expand.grid(
    secondaryFactor = levels(onlyFactors$secondaryFactor), primaryFactor = levels(onlyFactors$primaryFactor)
  )
  possibleCombis$rowId <- 1:nrow(possibleCombis)  # Id is necessary as merge() scrambles order; see observedCombis

  # Get colors for each possible combination
  if (options[["secondaryFactor"]] != "") {
    nSecondaryLevels <- nlevels(onlyFactors$secondaryFactor)
    levelColors      <- jaspGraphs::JASPcolors(palette = options[["colorPalette"]], asFunction = TRUE)(nSecondaryLevels)
    possibleCombis$color <- levelColors

  } else if (options[["colorAnyway"]]) {
    nPrimaryLevels       <- nlevels(onlyFactors$primaryFactor)
    levelColors          <- jaspGraphs::JASPcolors(palette = options[["colorPalette"]], asFunction = TRUE)(nPrimaryLevels)
    possibleCombis$color <- levelColors

  } else {
    possibleCombis$color <- "black"  # Is not used further
  }

  # Reduce possibleCombis to observedCombis
  observedCombis <- merge(possibleCombis, onlyFactors)
  observedCombis <- observedCombis[order(observedCombis$rowId), ] # Re-order rows according to id
  observedCombis <- observedCombis[ , c("primaryFactor", "secondaryFactor", "color", "rowId")]  # Re-order columns

  uniqueCombis   <- dplyr::count(observedCombis, pick(everything()))

  numberOfClouds <- nrow(uniqueCombis)

  return(
    list(numberOfClouds = numberOfClouds, colors = uniqueCombis$color, uniqueCombis = uniqueCombis)
  )
}  # End .rainInfoFactorCombinations()



# .rainSetVioSides() ----
# Either default all right orientation or as customSides from user in GUI
# Output is as long as there are rainclouds in the plot
# because each cloud needs own side specified in point.args.pos argument of ggrain:geom_rain()
# see also .rainNudgeForEachCloud()
.rainSetVioSides <- function(options, dataset, infoFactorCombinations) {

  defaultSides  <- rep("r", infoFactorCombinations$numberOfClouds)

  if (options[["numberOfClouds"]] == infoFactorCombinations$numberOfClouds && options[["customSides"]]) {
    outputSides <- tolower(options[["customizationTable"]][[1]]$values)
    error <- FALSE
  } else {
    outputSides <- defaultSides
    error <- TRUE
  }

  return(list(sides = outputSides, error = error))
}  # End .rainSetVioSides()



# .rainNudgeForEachCloud() ----
# Depending on default/custom orientation
# For example, if there are two clouds and options$customSides is "LL"
# then vioNudge should be c(options$vioNudge * -1, options$vioNudge * -1)
# because options$vioNudge is inverted (* -1) as violins are flipped to left (instead of default right).
.rainNudgeForEachCloud <- function(inputNudge, vioSides) {
  nudgeVector <- rep(inputNudge, length(vioSides))
  for (i in 1:length(vioSides)) if (vioSides[i] == "l") nudgeVector[i] <- nudgeVector[i] * -1
  return(nudgeVector)
}  # End .rainNudgeForEachCloud()



# .rainPositionNudgeGroups() ----
# ggplot2::position_nudge() with one horizontal nudge per group (nudgePerGroup[group]),
# so it does not depend on how many points the density of each violin has.
.rainPositionNudgeGroups <- function(nudgePerGroup) {
  ggplot2::ggproto(NULL, ggplot2::PositionNudge,
    setup_params = function(self, data) list(x = nudgePerGroup[data$group], y = data$nudge_y)
  )
}  # End .rainPositionNudgeGroups()



# .rainGeomRain() ----
# Call of ggrain:geom_rain() with prior set up of all input arguments
.rainGeomRain <- function(dataset, options, infoFactorCombinations, vioSides, boxPosition, plotInProgress) {

  # Arguments for the cloud elements: Violin, Box, Point, observationId lines
  showVioGuide    <- options[["secondaryFactor"]] == ""
  vioArgs         <- list(alpha = options[["vioOpacity"]], adjust = options[["vioSmoothing"]], lwd = options[["vioOutlineWidth"]])

  # Determine violin outline color handling
  # For "black" or "none", use fixed color. For "colorPalette", we'll use after_scale(fill) in mapping
  vioOutlineOption <- options[["vioOutline"]]
  if (vioOutlineOption == "black") {
    vioArgs$colour <- "black"
  } else if (vioOutlineOption == "none") {
    vioArgs$colour <- NA
  }
  # For "colorPalette", color will be set via mapping later

  # Determine box outline color handling
  boxOutlineOption <- options[["boxOutline"]]
  boxArgs <- list(outlier.shape = NA, alpha = options[["boxOpacity"]], show.legend = FALSE, lwd = options[["boxOutlineWidth"]])
  if (boxOutlineOption == "black") {
    boxArgs$colour <- "black"
  } else if (boxOutlineOption == "none") {
    boxArgs$colour <- NA
  }
  # For "colorPalette", color will be set via mapping later

  showPointGuide <- options[["covariate"]] != ""
  pointArgs      <- list(alpha = options[["pointOpacity"]], show.legend = showPointGuide, size = options[["pointSize"]])

  lineArgs <- list(alpha = options[["observationIdLineOpacity"]], show.legend = FALSE, lwd = options[["observationIdLineWidth"]])
  if (options[["secondaryFactor"]] == "") lineArgs$colour <- "black"
  if (isFALSE(options[["showPoint"]])) lineArgs$alpha <- 0

  # Violin positioning
  vioNudgeForEachCloud <- .rainNudgeForEachCloud(options[["vioNudge"]], vioSides)  # Based on default/custom orientation
  # Violins are drawn per group, and groups with fewer than two observations have no violin. A discrete
  # covariate splits a cloud into several groups only when it sets the violin outline colour: outline
  # "colorPalette" without a fill colour. A fixed outline colour or one taken from the fill (see the end of
  # this function) drops the colour from the grouping. So the nudge and side of each group come from its cloud.
  vioColorFromCovariate <- vioOutlineOption == "colorPalette" && options[["secondaryFactor"]] == "" && !options[["colorAnyway"]]
  vioGroupMapping       <- if (vioColorFromCovariate) NULL else ggplot2::aes(colour = ggplot2::after_scale(fill))
  rowGroups  <- ggplot2::layer_data(plotInProgress + ggplot2::geom_blank(mapping = vioGroupMapping))$group
  rowClouds  <- as.integer(interaction(dataset$primaryFactor, dataset$secondaryFactor, drop = TRUE, lex.order = TRUE))
  groupCloud <- rowClouds[match(seq_len(max(rowGroups)), rowGroups)]
  vioArgsPos <- list(
    width = options[["vioHeight"]], position = .rainPositionNudgeGroups(vioNudgeForEachCloud[groupCloud]),
    side = vioSides[groupCloud]
  )

  # Box positioning
  boxArgsPos <- list(width = options[["boxWidth"]], position = boxPosition)

  # Point positioning
  negativePointNudge <- if (!options[["customSides"]]) {
    options[["pointNudge"]] * -1  # This way all nudges in the GUI are positive by default
  } else {
    0                        # CustomSides fixes points to Axis ticks (see HelpButton in .qml)
  }
  jitter <- if (!options[["jitter"]]) 0
  pointArgsPos   <- list(
    position = ggpp::position_jitternudge(
      nudge.from = "jittered",
      width      = options[["pointSpread"]], # xJitter
      x          = negativePointNudge,       # Nudge
      height     = jitter,                   # Jitter, particularly interesting for likert data
      seed       = 1                         # Reproducible jitter
    )
  )

  # Cov and id
  covArg <- if (options[["covariate"]] == "")                                           NULL else "covariate"  # Must be string
  idArg  <- if (options[["observationId"]]  == "" || options[["primaryFactor"]] == "")  NULL else "observationId"
            # primaryFactor condition necessary because if user input primaryFactor, then adds observationId input,
            # and then removes primaryFactor again, JASP/GUI/qml will not remove observationId input

  # Call geom_rain()
  output <- ggrain::geom_rain(

    violin.args = c(vioArgs, list(stat = StatHalfYdensity_custom)),
    boxplot.args = boxArgs, point.args = pointArgs, line.args = lineArgs,

    rain.side        = NULL,  # Necessary for neat positioning
    violin.args.pos  = vioArgsPos,
    boxplot.args.pos = boxArgsPos,
    point.args.pos   = pointArgsPos,
    line.args.pos    = pointArgsPos,  # Dependent on points

    cov         = covArg,
    id.long.var = idArg,
    likert      = FALSE  # TRUE won´t work because of ggpp:position_jitternudge() in pointArgsPos
                         # instead use height argument in ggpp:position_jitternudge()
  )  # End geom_rain()

  # for debugging
  # plotInProgress + output

  # For colorPalette outline option, set the colour to match fill using after_scale
  # This allows per-group colors while avoiding length mismatch issues
  useColorFromFill <- (options[["secondaryFactor"]] != "" || options[["colorAnyway"]])

  # Determine layer indices based on whether id.long.var is set
  # When id.long.var is NULL: layers are [1=violin, 2=boxplot, 3=point]
  # When id.long.var is set: layers are [1=line, 2=violin, 3=boxplot, 4=point] (Lines come FIRST!)
  hasIdLines <- !is.null(idArg)

  if (hasIdLines) {
    lineLayerIdx <- 1
    violinLayerIdx <- 2
    boxLayerIdx <- 3
    pointLayerIdx <- 4
  } else {
    lineLayerIdx <- NULL
    violinLayerIdx <- 1
    boxLayerIdx <- 2
    pointLayerIdx <- 3
  }

  if (vioOutlineOption == "colorPalette" && useColorFromFill) {
    # Violin layer - use after_scale(fill) for color
    # Don't suppress legend entirely - we just want to suppress the colour aesthetic from legend
    # The fill aesthetic should still contribute to the legend
    output[[violinLayerIdx]]$mapping <- utils::modifyList(
      output[[violinLayerIdx]]$mapping %||% ggplot2::aes(),
      ggplot2::aes(colour = ggplot2::after_scale(fill))
    )
  }

  if (boxOutlineOption == "colorPalette" && useColorFromFill) {
    # Box layer - use after_scale(fill) for color
    output[[boxLayerIdx]]$mapping <- utils::modifyList(
      output[[boxLayerIdx]]$mapping %||% ggplot2::aes(),
      ggplot2::aes(colour = ggplot2::after_scale(fill))
    )
  }

  return(output)
}  # End .rainGeomRain()

StatHalfYdensity_custom <- ggplot2::ggproto(
  "StatHalfYdensity", ggplot2::StatBoxplot,
  required_aes = c("x", "y"),
  non_missing_aes = c("weight", "split"),

  compute_group = function(
    data, scales, width = NULL, bw = "nrd0", adjust = 1,
    kernel = "gaussian", trim = TRUE, na.rm = FALSE) {

    if (length(data$y) < 2) return(data.frame())

    # Handle weights
    weights <- if (!is.null(data$weight)) data$weight / sum(data$weight) else NULL

    # Compute density using stats::density directly to guarantee n=512
    if (trim) {
      range <- range(data$y, na.rm = TRUE)
      dens <- stats::density(data$y, weights = weights, bw = bw, adjust = adjust,
                             kernel = kernel, n = 512, from = range[1], to = range[2])
    } else {
      dens <- stats::density(data$y, weights = weights, bw = bw, adjust = adjust,
                             kernel = kernel, n = 512) # Default cut=3 extends range
    }

    df <- data.frame(y = dens$x, density = dens$y)
    df$scaled <- df$density / max(df$density, na.rm = TRUE)
    df$violinwidth <- df$scaled
    df$n <- length(data$y)
    df$count <- df$density * df$n

    df
  },

  compute_panel = function(
    self, data, scales, width = NULL, bw = "nrd0", adjust = 1,
    kernel = "gaussian", trim = TRUE, na.rm = FALSE, scale = "area") {

    # Use compute_group to get densities for each group
    # Note: this simple implementation ignores 'scale' parameter (area vs count)
    # But for raincloud plots in JASP, standard density scaling is likely sufficient.
    # To fully support 'scale' argument would require more complex logic.
    # Given we just need 512 points, letting compute_group handle it per group is safest.

    # However, ggplot2::StatYdensity$compute_panel calls compute_group and then scales across groups
    # If we overwrite compute_group, we might not need to overwrite compute_panel?
    # But the original code overwrote BOTH to pass quantiles=c().

    # If we revert to default compute_panel, it will call OUR compute_group?
    # Yes, usually.

    ggplot2::StatYdensity$compute_panel(
      data, scales, width = width, bw = bw, adjust = adjust,
      kernel = kernel, trim = trim, na.rm = na.rm, scale = scale)
  }
)


# .rainOutlineColor() ----
# Sets the Outline color of violins and boxes
.rainOutlineColor <- function(options, inputOutline, infoFactorCombinations) {

  output <- NULL

  if (inputOutline == "black") {
    output <- rep("black", infoFactorCombinations$numberOfClouds)
  } else if (inputOutline == "none") {
    output <- rep(NA, infoFactorCombinations$numberOfClouds)
  } else if (options[["numberOfClouds"]] == infoFactorCombinations$numberOfClouds &&
             options[["customColors"]] &&
             options[["secondaryFactor"]] == ""  # Currently not possible with secondaryFactor because of meanLines and stuff
  ) {
    output <- infoFactorCombinations$color
  } else if (inputOutline == "colorPalette") {
    if (options[["secondaryFactor"]] != "" || options[["colorAnyway"]]) {
      output <- infoFactorCombinations$colors
    } else {
      output <- rep("black", infoFactorCombinations$numberOfClouds)
    }
  }

  return(output)
}  # End .rainOutlineColor()



# .rainWhiskers() ----
# Creates the lower and upper whiskers for each boxplot
# The idea is to draw orthogonal lines as the end of the lines that originate from the box.
# Thus, we get the corresponding y-values from boxData and then draw a geom "errorbar" that
# starts and ends at that position, what remains is the orthogonal whisker.
# I am aware there is also the following approach:
# https://stackoverflow.com/questions/12993545/put-whisker-ends-on-boxplot
# HOWEVER, if boxOpacity != 1, then stat_boxplot(geom = "errorbar") will lead to a line that crosses through the boxbody
# and that looks ugly.
.rainWhiskers <- function(options, boxData, infoFactorCombinations, boxPosition) {

  lowerEnds <- boxData$ymin
  upperEnds <- boxData$ymax

  # Determine whisker color based on boxOutline option
  boxOutlineOption <- options[["boxOutline"]]
  useColorFromFill <- (options[["secondaryFactor"]] != "" || options[["colorAnyway"]])

  if (boxOutlineOption == "colorPalette" && useColorFromFill) {
    # Use after_scale to match fill color
    lowerWhiskers <- ggplot2::stat_summary(
      fun = median, geom = "errorbar", width = options[["boxWidth"]], position = boxPosition,
      ggplot2::aes(ymin = ggplot2::after_stat(y) - (ggplot2::after_stat(y) - lowerEnds),
                   ymax = ggplot2::after_stat(y) - (ggplot2::after_stat(y) - lowerEnds),
                   colour = ggplot2::after_scale(fill)),
      lwd = options[["boxOutlineWidth"]], show.legend = FALSE
    )

    upperWhiskers <- ggplot2::stat_summary(
      fun = median, geom = "errorbar", width = options[["boxWidth"]], position = boxPosition,
      ggplot2::aes(ymin = ggplot2::after_stat(y) + abs(ggplot2::after_stat(y) - upperEnds),
                   ymax = ggplot2::after_stat(y) + abs(ggplot2::after_stat(y) - upperEnds),
                   colour = ggplot2::after_scale(fill)),
      lwd = options[["boxOutlineWidth"]], show.legend = FALSE
    )
  } else {
    # Use fixed color (black or NA)
    whiskerColor <- if (boxOutlineOption == "none") NA else "black"

    lowerWhiskers <- ggplot2::stat_summary(
      fun = median, geom = "errorbar", width = options[["boxWidth"]], position = boxPosition,
      ggplot2::aes(ymin = ggplot2::after_stat(y) - (ggplot2::after_stat(y) - lowerEnds), ymax = ggplot2::after_stat(y) - (ggplot2::after_stat(y) - lowerEnds)),
      color = whiskerColor,
      lwd = options[["boxOutlineWidth"]], show.legend = FALSE
    )

    upperWhiskers <- ggplot2::stat_summary(
      fun = median, geom = "errorbar", width = options[["boxWidth"]], position = boxPosition,
      ggplot2::aes(ymin = ggplot2::after_stat(y) + abs(ggplot2::after_stat(y) - upperEnds), ymax = ggplot2::after_stat(y) + abs(ggplot2::after_stat(y) - upperEnds)),
      color = whiskerColor,
      lwd = options[["boxOutlineWidth"]], show.legend = FALSE
    )
  }

  return(list(lowerWhiskers = lowerWhiskers, upperWhiskers = upperWhiskers))
}  # End .rainWhiskers()



# .rainMeansAndLines() ----
.rainMeansAndLines <- function(options, boxPosVec, aesX, aesFill, infoFactorCombinations, meanPosition) {

  # Determine if we should use per-group colors (after_scale(fill)) or fixed colors
  useColorFromFill <- (options[["secondaryFactor"]] != "" || options[["colorAnyway"]])

  means <- if (options[["mean"]]) {
    if (useColorFromFill) {
      # Use after_scale(fill) for per-group colors
      ggplot2::stat_summary(
        fun = mean, geom = "point",
        mapping = ggplot2::aes(x = !!aesX, fill = !!aesFill, colour = ggplot2::after_scale(fill)),
        shape = 18, size = options[["meanSize"]], alpha = 1, show.legend = FALSE, position = meanPosition
      )
    } else {
      # No coloring, use black
      ggplot2::stat_summary(
        fun = mean, geom = "point",
        mapping = ggplot2::aes(x = !!aesX, fill = !!aesFill),
        color = "black",
        shape = 18, size = options[["meanSize"]], alpha = 1, show.legend = FALSE, position = meanPosition
      )
    }
  }

  meanLinesGroupMapping <- if (options[["secondaryFactor"]] == "") 1 else aesFill

  meanLines <- if (options[["mean"]] && options[["meanLines"]]) {  # Needs options$mean as qml wont uncheck options$meanLines
    if (useColorFromFill && options[["secondaryFactor"]] != "") {
      # Use after_scale(fill) for per-group line colors
      ggplot2::stat_summary(
        fun = mean, geom = "line",
        mapping = ggplot2::aes(group = !!meanLinesGroupMapping, colour = ggplot2::after_scale(fill)),
        alpha = options[["meanLinesOpacity"]], position = meanPosition, lwd = options[["meanLinesWidth"]]
      )
    } else {
      # Use black for lines
      ggplot2::stat_summary(
        fun = mean, geom = "line", mapping = ggplot2::aes(group = !!meanLinesGroupMapping),
        color = "black", alpha = options[["meanLinesOpacity"]], position = meanPosition, lwd = options[["meanLinesWidth"]]
      )
    }
  }

  return(list(means = means, meanLines = meanLines))
}  # End .rainMeansAndLines()



# .rainCaption() ----
# CSS formatting works through ggtext::element_markdown(); see .rainFillPlot()
.rainCaption <- function(options, dataInfo, inputVariable, intervalBounds, warningAxisLimits, errorVioSides, infoFactorCombinations) {

  # Get exclusions specific to this variable (from factor columns + this dependent variable)
  varExclusions <- dataInfo$numberOfExclusionsPerVariable[[inputVariable]]
  exclusions <- if (!is.null(varExclusions) && varExclusions > 0) {
    gettextf("Not shown are %s observations due to missing data.", varExclusions)
  }

  if (options[["meanIntervalCustom"]]) {
    if (intervalBounds$successfulComputation) {
      meanInterval <- gettextf("Interval around mean is custom.")
    } else {
      meanInterval <- gettextf("<span style = 'color: darkorange'>Error with custom interval: Specified number of clouds does not match clouds in plot.</span>")
    }
  } else if (options[["meanInterval"]]) {
    if (options[["meanIntervalOption"]] == "se") {
      meanInterval <- gettextf("Interval around mean represents ± 1 standard error")
    } else if (options[["meanIntervalOption"]] == "sd") {
      meanInterval <- gettextf("Interval around mean represents ± 1 standard deviation")
    } else if (options[["meanIntervalOption"]] == "ci") {
      meanInterval <- gettextf(
        "Interval around mean represents %d%% confidence interval.", options[["meanCiWidth"]] * 100)
    } else {
      meanInterval <- NULL
    }
  } else {
    meanInterval <- NULL
  }

  jitter <- if (options[["jitter"]]) gettextf("Points are slightly jittered from their true values.")

  warningAxisLimits <- if (warningAxisLimits) {
    gettextf("<span style = 'color: darkorange'> Warning! Some data is not shown<br>because it lies outside of the interval set by the custom axis limits.</span>")
  }

  errorVioSides <- if (errorVioSides && options[["customSides"]]) {
    gettextf("<span style = 'color: darkorange'> Error with custom orientation: Specified number of clouds does not match clouds in plot.<br>Reverted to default all 'R'. Point nudge set to 0.</span>")
  }

  errorCustomColors <- if (options[["numberOfClouds"]] != infoFactorCombinations$numberOfClouds &&
                           options[["customColors"]] &&
                           options[["secondaryFactor"]] == ""  # Currently not possible with secondaryFactor because of meanLines and stuff
  ) {
    gettextf("<span style = 'color: darkorange'> Error with custom color: Specified number of clouds does not match clouds in plot.<br>Ignoring custom color input.</span>")
  }

  output <- paste0(exclusions, "\n\n", meanInterval, "\n\n", jitter, "\n\n", warningAxisLimits, "\n\n", errorVioSides, "\n\n", errorCustomColors)
  return(output)
}  # End .rainCaption()



# .rainCreateTables ----
.rainCreateTables <- function(jaspResults, dataInfo, options, ready) {

  if (!options[["table"]]) return()

  # Create container in jaspResults
  if (is.null(jaspResults[["containerTables"]])) {

    jaspResults[["containerTables"]] <- createJaspContainer(title = gettext("Statistics"))
    jaspResults[["containerTables"]]$dependOn(
      c(
        "dependentVariables", "table", "tableBoxStatistics"
      )
    )
  }  # End create container

  # Access through container object
  container <- jaspResults[["containerTables"]]

  # Placeholder table, if no dependentVariables
  if (!ready) {
    placeholderTable <- createJaspTable(title = "", dependencies = c("dependentVariables"))
    placeholderTable <- .rainAddTableColumns(options, placeholderTable)
    container[["placeholderTable"]] <- placeholderTable
    return()
  }

  # Table for each dependentVariable
  for (variable in options[["dependentVariables"]]) {

    # If table for variable already exists, we can skip recreating table
    if (!is.null(container$variable)) next

    variableTable <- createJaspTable(title = variable)
    variableTable$dependOn(optionContainsValue = list(dependentVariables = variable))  # Depends on respective variable
    variableTable <- .rainAddTableColumns(options, variableTable)

    .rainFillTable(jaspResults, dataInfo, variable, options, variableTable)

    container[[variable]] <- variableTable

  }  # End of for loop

}  # End .rainCreateTables()



# .rainAddTableColumns() ----
.rainAddTableColumns <- function(options, inputTable) {

  tableInProgress <- inputTable

  # Add columns; names of boxplot statistics are like extracted from ggplot, see boxData and .rainFillTable
  tableInProgress$addColumnInfo(name = "primaryFactor", title = gettextf("Primary Factor"), type = "string")

  if (options[["secondaryFactor"]] != "") {
    tableInProgress$addColumnInfo(name = "secondaryFactor", title = gettextf("Secondary Factor"), type = "string")
  }

  tableInProgress$addColumnInfo(name = "n", title = gettextf("<i>N</i>"), type = "integer")

  if (options[["tableBoxStatistics"]]) {
    tableInProgress$addColumnInfo(name = "ymin",   title = gettextf("Lower Whisker"),   type = "number", format = "dp:2")
    tableInProgress$addColumnInfo(name = "lower",  title = gettextf("25th Percentile"), type = "number", format = "dp:2")
    tableInProgress$addColumnInfo(name = "middle", title = gettextf("Median"),          type = "number", format = "dp:2")
    tableInProgress$addColumnInfo(name = "upper",  title = gettextf("75th Percentile"), type = "number", format = "dp:2")
    tableInProgress$addColumnInfo(name = "ymax",   title = gettextf("Upper Whisker"),   type = "number", format = "dp:2")
  }

  if (options[["mean"]]) {
    tableInProgress$addColumnInfo(name = "mean", title = gettextf("Mean"), type = "number", format = "dp:2")
    # if (options[["meanInterval"]])
    #   tableInProgress$addColumnInfo(name = "sd", title = gettextf("Standard Deviation"), type = "number", format = "dp:2")
  }

  if (options[["mean"]] && (options[["meanInterval"]] || options[["meanIntervalCustom"]]) && options[["meanIntervalOption"]] == "ci") {
    thisOverTitle <- gettextf("%s%% CI for Mean Difference", options[["meanCiWidth"]] * 100)
    tableInProgress$addColumnInfo(name="lowerBound", type = "number", title = gettext("Lower"), overtitle = thisOverTitle)
    tableInProgress$addColumnInfo(name="upperBound", type = "number", title = gettext("Upper"), overtitle = thisOverTitle)
  }

  if (options[["mean"]] && options[["meanInterval"]] && options[["meanIntervalOption"]] == "se" && !options[["meanIntervalCustom"]]) {
    tableInProgress$addColumnInfo(name = "se", title = gettextf("Standard Error"), type = "number", format = "dp:2")
  }

  if (options[["mean"]] && options[["meanInterval"]] && options[["meanIntervalOption"]] == "sd" && !options[["meanIntervalCustom"]]) {
    tableInProgress$addColumnInfo(name = "sd", title = gettextf("Standard Deviation"), type = "number", format = "dp:2")
  }

  tableInProgress$showSpecifiedColumnsOnly <- TRUE  # Only show columns that were added

  return(tableInProgress)
}  # End .rainAddTableColumns()



# .rainFillTable() ----
.rainFillTable <- function(jaspResults, dataInfo, inputVariable, options, inputTable) {

  # Extract statistics from corresponding plot
  plotContainer <- jaspResults[["containerRaincloudPlots"]]
  targetJaspPlot <- plotContainer[[inputVariable]]
  targetPlotObject <- targetJaspPlot[["plotObject"]]
  if (jaspGraphs::isJaspPlotRecipe(targetPlotObject))
    targetPlotObject <- jaspGraphs::materializeJaspPlotRecipe(targetPlotObject)
  layers <- ggplot2::ggplot_build(targetPlotObject)$data

  # Extract observed factor combinations and remove duplicate levels of primaryFactor for table
  # Filter to complete cases for this variable so the n counts are correct
  filteredDataset <- dataInfo$dataset[complete.cases(dataInfo$dataset[[inputVariable]]), ]
  combinations <- .rainInfoFactorCombinations(filteredDataset, options)$uniqueCombis
  primaryLevels <- as.character(combinations$primaryFactor)
  previousLevel <- primaryLevels[1]
  tidyLevels <- c(previousLevel)
  if (length(primaryLevels) > 1) {
    for (i in 2:length(primaryLevels)) {
      if (primaryLevels[i] == previousLevel) {
        tidyLevels <- c(tidyLevels, "")
      } else {
        tidyLevels <- c(tidyLevels, primaryLevels[i])
        previousLevel <- primaryLevels[i]
      }
    }
  }
  combinations$primaryFactor <- tidyLevels

  boxDataIndex <- if (options[["observationId"]] == "") 2 else 3
  boxData <- layers[[boxDataIndex]]

  tableStatistics <- cbind(combinations, boxData)

  if (options[["mean"]]) {
    meanDataIndex <- if (options[["observationId"]] == "") 6 else 7
    tableStatistics$mean <- layers[[meanDataIndex]]$y_orig
  }
  if (options[["meanInterval"]] || options[["meanIntervalCustom"]]) {
    tableStatistics$lowerBound <- dataInfo$intervalBounds[[inputVariable]]$lowerBound
    tableStatistics$se         <- dataInfo$intervalBounds[[inputVariable]]$se
    tableStatistics$sd         <- dataInfo$intervalBounds[[inputVariable]]$sd
    tableStatistics$upperBound <- dataInfo$intervalBounds[[inputVariable]]$upperBound
  }

  # Add statistics to table
  inputTable$setData(tableStatistics)

  # Footnote - use per-variable exclusions
  sampleSize <- gettextf("<i>N</i><sub>Total</sub> = %s.", dataInfo$sampleSize)
  # Get exclusions specific to this variable (from factor columns + this dependent variable)
  varExclusions <- dataInfo$numberOfExclusionsPerVariable[[inputVariable]]
  exclusions <- if (!is.null(varExclusions) && varExclusions > 0) {
    gettextf("This excludes %s observations due to missing data.", varExclusions)
  }
  sampleExclusionSpacer <- if (!is.null(exclusions)) " "
  meanInterval <- if (options[["meanIntervalCustom"]]) {
    gettextf("<br>Interval around mean is custom.")
  } else if (options[["meanInterval"]] && options[["meanIntervalOption"]] == "ci") {
    gettextf(
      "<br>Interval around mean represents %d%% confidence interval.",
      options[["meanCiWidth"]] * 100
    )
  }

  footnote <- paste0(sampleSize, sampleExclusionSpacer, exclusions, meanInterval)
  inputTable$addFootnote(footnote)
}  # End .rainFillTable()
