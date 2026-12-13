flexplotInternal <- function(jaspResults, dataset, options) {
  plotOptions <- c("alpha", "bw", "confidence", "dependent", "ghost", "intervals", "jitx", "jity",
                   "nameCols", "nameLegend", "nameRows", "nameX", "nameY", "palette",
                   "paneledVars", "theme", "type", "variables")
  plot <- createJaspPlot(title = "Flexplot", width = 600, height = 450)
  plot$dependOn(plotOptions)
  plot$addCitation("Fife, D. A. (2022). Flexplot: Graphically-based data analysis. Psychological Methods, 27(4):477-496. doi: 10.1037/met0000424.")
  jaspResults[["flex_Plot"]] <- plot

  if (options$dependent == "")
    return(invisible(NULL))

  columns <- unique(c(options$dependent, unlist(options$variables), unlist(options$paneledVars)))
  if (is.null(dataset))
    dataset <- .readDataSetToEnd(columns = columns)

  plot$plotObject <- jaspGraphs::createJaspPlotRecipe(
    fun = .drawFlexplot,
    args = list(data = dataset[, columns, drop = FALSE],
                options = options[plotOptions],
                seed = sample.int(.Machine$integer.max, 1L))
  )
  invisible(NULL)
}

# The package's JASP adapter builds and stores a ggplot in one call. Keep the
# plot construction here so editing can redraw it from the stored inputs.
.drawFlexplot <- function(data, options, seed) {
  withr::local_seed(seed)
  predictors <- unlist(options$variables)
  panels <- unlist(options$paneledVars)

  rhs <- if (length(predictors)) Reduce(function(x, y) call("+", x, y), lapply(predictors, as.name)) else 1
  if (length(predictors) && length(panels)) {
    panelTerms <- Reduce(function(x, y) call("+", x, y), lapply(panels, as.name))
    rhs <- call("|", rhs, panelTerms)
  }
  formula <- stats::as.formula(call("~", as.name(options$dependent), rhs))

  ghost <- if (options$ghost && length(predictors) && is.numeric(data[[predictors[1L]]]))
    grDevices::rgb(195 / 255, 0, 0, .3)
  spread <- c("Quartiles" = "quartiles", "Standard errors" = "sterr", "Standard deviations" = "stdev")
  method <- tolower(options$type)
  suppressSmooth <- method == "none"
  method <- switch(method, regression = "lm", none = "loess", method)

  plot <- flexplot::flexplot(
    formula, data = data, method = method, se = options$confidence, alpha = options$alpha,
    ghost.line = ghost, suppress_smooth = suppressSmooth, spread = spread[[options$intervals]],
    jitter = c(options$jitx, options$jity)
  )
  plot <- flexplot:::theme_it(plot, options$theme)
  palette <- switch(options$palette,
    Nature = ggsci::scale_color_npg(),
    AAAS = ggsci::scale_color_aaas(),
    Lancet = ggsci::scale_color_lancet(),
    JCO = ggsci::scale_color_jco(),
    Tron = ggsci::scale_color_tron(),
    Dark = ggsci::scale_color_tron()
  )
  plot <- plot + palette
  if (options$bw)
    plot <- flexplot:::convert_to_grayscale(plot)
  if (length(panels) && options$nameCols == "")
    options$nameCols <- jaspBase::decodeColNames(panels[1L])
  if (length(panels) > 1L && options$nameRows == "")
    options$nameRows <- jaspBase::decodeColNames(panels[2L])
  flexplot:::fancifyMyLabels_strings(plot, options)
}
