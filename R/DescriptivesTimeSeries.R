#
# Copyright (C) 2013-2018 University of Amsterdam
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

DescriptivesTimeSeriesInternal <- function(jaspResults, dataset, options) {
    .DescriptivesTimeSeries(jaspResults, dataset, options)
}

.DescriptivesTimeSeries <- function(jaspResults, dataset, options) {

  ready <- options[["dependent"]] != ""

  dataset <- .tsPrepareData(jaspResults, dataset, options, ready)$data
  ready <- ready && nrow(dataset) > 0L

  .tsDescriptivesTable(jaspResults, dataset, options, ready, position = 1, dependencies = c(.tsDescriptivesDependencies(), "descriptivesTableTransposed"))

  .tsTimeSeriesPlotDescriptives(jaspResults, dataset, options, ready, position = 2, dependencies = c(.tsDescriptivesDependencies(), "timeSeriesPlot", "timeSeriesPlotType", "timeSeriesPlotDistribution"))

  .tslagPlotDescriptives(jaspResults, dataset, options, ready, position = 3, dependencies = c(.tsDescriptivesDependencies(), "lagPlot", "lagPlotLag", "lagPlotRegressionType", "lagPlotRegressionLine", "lagPlotRegressionCi", "lagPlotRegressionCiLevel"))

  .tsACFDescriptives(jaspResults, dataset, options, ready, position = 4, dependencies = c(.tsDescriptivesDependencies(), "acf", "acfCi", "acfCiLevel", "acfCiType", "acfZeroLag", "acfMaxLag", "acfNaAction"))

  .tsPACFDescriptives(jaspResults, dataset, options, ready, position = 5, dependencies = c(.tsDescriptivesDependencies(), "pacf", "pacfCi", "pacfCiLevel", "pacfCiType", "pacfMaxLag", "pacfNaAction"))
}

.tsDescriptivesDependencies <- function() {
  return(c(
    "dependent", "time",
    "filter", "filterBy", "rowStart", "rowEnd",
    "timeStart", "timeEnd", "dateStart", "dateEnd"
  ))
}

.tsTimeSeriesPlotDescriptives <- function(jaspResults, dataset, options, ready, position, dependencies) {
  if (!options$timeSeriesPlot) {
    return()
  }

  if (is.null(jaspResults[["timeSeriesPlot"]])) {
    plot <- createJaspPlot(title = gettext("Time Series Plot"), width = 660)
    plot$dependOn(dependencies)
    plot$position <- position

    jaspResults[["timeSeriesPlot"]] <- plot

    if (!ready) {
      return()
    }

    .tsFillTimeSeriesPlot(
      plot, dataset, options,
      type = options$timeSeriesPlotType,
      distribution = options$timeSeriesPlotDistribution
    )
  }
}

.tslagPlotDescriptives <- function(jaspResults, dataset, options, ready, position, dependencies) {
  if (!options$lagPlot) {
    return()
  }

  if (is.null(jaspResults[["lagPlot"]])) {
    plot <- createJaspPlot(title = gettext("Lag Plot"))
    plot$dependOn(dependencies)
    plot$position <- position

    jaspResults[["lagPlot"]] <- plot

    if (!ready) {
      return()
    }

    .tsFillLagPlot(plot, dataset, options)
  }
}

.tsFillLagPlot <- function(lagPlot, dataset, options) {
  # create lag version of y
  if (options$lagPlotLag >= length(dataset$y)) {
    .quitAnalysis(gettextf("The specified lag, %1$s, is too large given the %2$s observations in the data. Please choose a smaller lag.", options$lagPlotLag, length(dataset$y)))
  }
  yLag <- c(rep(NA, options$lagPlotLag), dataset$y[1:(length(dataset$y) - options$lagPlotLag)])

  yName <- decodeColNames(options$dependent[1])
  xName <- paste0(yName, "<sub>t - ", options$lagPlotLag, "</sub>")
  yName <- paste0(yName, "<sub>t</sub>")

  dat <- data.frame(y = dataset$y, yLag)
  dat <- na.omit(dat)

  breaks <- jaspGraphs::getPrettyAxisBreaks(c(dat$y, dat$yLag))

  lagPlot$plotObject <- jaspGraphs::createJaspPlotRecipe(
    fun = .tsDrawLagPlot,
    args = list(x = dat$yLag, y = dat$y, xName = xName, yName = yName,
                breaks = breaks, addSmooth = options$lagPlotRegressionLine,
                addSmoothCI = options$lagPlotRegressionCi, smoothCIValue = options$lagPlotRegressionCiLevel,
                forceLinearSmooth = options$lagPlotRegressionType == "linear")
  )

  return()
}

.tsDrawLagPlot <- function(x, y, xName, yName, breaks, addSmooth, addSmoothCI, smoothCIValue, forceLinearSmooth) {
  p <- jaspGraphs::JASPScatterPlot(
    x, y,
    xName = xName,
    yName = yName,
    addSmooth = addSmooth,
    addSmoothCI = addSmoothCI,
    smoothCIValue = smoothCIValue,
    forceLinearSmooth = forceLinearSmooth,
    plotAbove = "none", plotRight = "none"
  )

  # make sure the y-axis and the x-axis have the same breaks
  p$subplots$mainPlot +
    ggplot2::scale_x_continuous(breaks = breaks, limits = range(breaks)) +
    ggplot2::scale_y_continuous(breaks = breaks, limits = range(breaks)) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw() +
    ggplot2::theme(
      axis.title.x = ggtext::element_markdown(),
      axis.title.y = ggtext::element_markdown()
    )
}

.tsACFDescriptives <- function(jaspResults, dataset, options, ready, position, dependencies) {
  if (!options$acf) {
    return()
  }

  if (is.null(jaspResults[["acfPlot"]])) {
    plot <- createJaspPlot(title = gettext("Autocorrelation Function"))
    plot$dependOn(dependencies)
    plot$position <- position

    jaspResults[["acfPlot"]] <- plot

    if (!ready) {
      return()
    }

    note <- .tsFillACF(plot,
      type = "ACF", dataset, options,
      zeroLag = options$acfZeroLag,
      maxLag = options$acfMaxLag,
      ci = options$acfCi,
      ciValue = options$acfCiLevel,
      ciType = options$acfCiType,
      missingValues = options[["acfNaAction"]]
    )
    if (!is.null(note))
      jaspResults[["acfMissingNote"]] <- createJaspHtml(text = note, position = position + 0.1, dependencies = dependencies)
  }
}

.tsPACFDescriptives <- function(jaspResults, dataset, options, ready, position, dependencies) {
  if (!options$pacf) {
    return()
  }

  if (is.null(jaspResults[["pacfPlot"]])) {
    plot <- createJaspPlot(title = gettext("Partial Autocorrelation Function"))
    plot$dependOn(dependencies)
    plot$position <- position

    jaspResults[["pacfPlot"]] <- plot

    if (!ready) {
      return()
    }

    note <- .tsFillACF(plot,
      type = "PACF", dataset, options,
      maxLag = options$pacfMaxLag,
      ci = options$pacfCi,
      ciValue = options$pacfCiLevel,
      ciType = options$pacfCiType,
      missingValues = options[["pacfNaAction"]]
    )
    if (!is.null(note))
      jaspResults[["pacfMissingNote"]] <- createJaspHtml(text = note, position = position + 0.1, dependencies = dependencies)
  }
}

.tsDescriptivesTable <- function(jaspResults, dataset, options, ready, position, dependencies) {
  if (!is.null(jaspResults[["descriptivesTable"]])) {
    return()
  }

  table <- createJaspTable(gettext("Descriptive Statistics"))
  table$dependOn(dependencies)
  table$position <- position
  table$showSpecifiedColumnsOnly <- TRUE
  table$transpose <- !options[["descriptivesTableTransposed"]] # the table is transposed by default

  table$addColumnInfo(name = "variable", title = " ", type = "string")
  table$addColumnInfo(name = "valid", title = gettext("Valid"), type = "integer")
  table$addColumnInfo(name = "missing", title = gettext("Missing"), type = "integer")
  table$addColumnInfo(name = "mean", title = gettext("Mean"), type = "number")
  table$addColumnInfo(name = "sd", title = gettext("Std. Deviation"), type = "number")
  table$addColumnInfo(name = "var", title = gettext("Variance"), type = "number")
  table$addColumnInfo(name = "range", title = gettext("Range"), type = "number")
  table$addColumnInfo(name = "min", title = gettext("Minimum"), type = "number")
  table$addColumnInfo(name = "max", title = gettext("Maximum"), type = "number")
  table$addColumnInfo(name = "start", title = gettext("Start"), type = "number")
  table$addColumnInfo(name = "end", title = gettext("End"), type = "number")
  table$addColumnInfo(name = "ar", title = gettext("Lag 1 Autocorrelation"), type = "number")

  jaspResults[["descriptivesTable"]] <- table

  if (ready) {
    na.omitted <- na.omit(dataset$y)
    yName <- options$dependent[1]

    nY <- length(na.omitted)
    minY <- if (nY > 0L) min(na.omitted) else NA_real_
    maxY <- if (nY > 0L) max(na.omitted) else NA_real_

    yLag <- c(NA_real_, head(dataset$y, -1L))
    corY <- if (sum(complete.cases(dataset$y, yLag)) >= 2L)
      cor(dataset$y, yLag, use = "complete.obs") else NA_real_

    rows <- data.frame(
      variable = yName,
      valid = nY,
      missing = nrow(dataset) - nY,
      mean = if (nY > 0L) mean(na.omitted) else NA_real_,
      sd = sd(na.omitted),
      var = var(na.omitted),
      range = maxY - minY,
      min = minY,
      max = maxY,
      start = if (nY > 0L) na.omitted[1] else NA_real_,
      end = if (nY > 0L) na.omitted[nY] else NA_real_,
      ar = corY
    )
    table$addRows(rows)
  }
}
