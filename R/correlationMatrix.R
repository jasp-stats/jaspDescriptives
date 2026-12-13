.plotCorrelationMatrixDescriptives <- function(dataset, variables, errors,
                                               displayDensity, rugs, binWidthType, numberOfBins) {
  n <- length(variables)
  font <- jaspGraphs::getGraphOption("fontsize")
  cells <- expand.grid(col = seq_len(n), row = seq_len(n))
  cells <- cells[cells$row <= cells$col, , drop = FALSE]
  cells$rowVariable <- factor(variables[cells$row], levels = variables)
  cells$colVariable <- factor(variables[cells$col], levels = variables)

  marginals <- lapply(seq_len(n), function(i) {
    if (errors[i] != "")
      return(NULL)
    x <- na.omit(dataset[[variables[i]]])
    histogram <- .descriptivesHistogram(x, binWidthType, numberOfBins)
    list(x = x, histogram = histogram, breaks = pretty(c(x, histogram$breaks), min.n = 3))
  })

  points <- fits <- bars <- densities <- rugMarks <- messages <- axisTitles <- vector("list", nrow(cells))
  xScales <- yScales <- vector("list", nrow(cells))
  valid <- logical(nrow(cells))

  inCell <- function(data, i) {
    data$rowVariable <- cells$rowVariable[i]
    data$colVariable <- cells$colVariable[i]
    data
  }

  # Match by grid position so that decoding variable labels cannot change the matching.
  facetScale <- function(row, col, scale) {
    force(scale)
    stats::as.formula(substitute(ROW == r & COL == c ~ scale, list(r = row, c = col)),
                      env = environment())
  }

  for (i in seq_len(nrow(cells))) {
    row <- cells$row[i]
    col <- cells$col[i]
    error <- if (errors[row] != "") errors[row] else errors[col]

    if (row != col && error == "") {
      pair <- na.omit(data.frame(x = dataset[[variables[col]]], y = dataset[[variables[row]]]))
      if (nrow(pair) == 0L)
        error <- gettext("No complete observations")
    }

    if (error != "") {
      messages[[i]] <- inCell(data.frame(x = .5, y = .5, label = paste(strwrap(error, width = 19L), collapse = "\n")), i)
      xScales[[i]] <- facetScale(row, col, ggplot2::scale_x_continuous(limits = c(0, 1), breaks = NULL))
      yScales[[i]] <- facetScale(row, col, ggplot2::scale_y_continuous(limits = c(0, 1), breaks = NULL))
      next
    }

    valid[i] <- TRUE
    xBreaks <- marginals[[col]]$breaks
    xScales[[i]] <- facetScale(row, col, ggplot2::scale_x_continuous(breaks = xBreaks, limits = range(xBreaks)))

    if (row == col) {
      marginal <- marginals[[col]]
      h <- marginal$histogram
      height <- h$counts
      yBreaks <- pretty(c(0, height))

      if (displayDensity) {
        height <- h$density
        dens <- density(marginal$x)
        yBreaks <- c(0, 1.05 * max(height, dens$y))
        keep <- dens$x >= min(xBreaks) & dens$x <= max(xBreaks)
        densities[[i]] <- inCell(data.frame(x = dens$x[keep], y = dens$y[keep]), i)
      }

      bars[[i]] <- inCell(data.frame(xmin = head(h$breaks, -1L), xmax = tail(h$breaks, -1L), ymax = height), i)
      if (rugs)
        rugMarks[[i]] <- inCell(data.frame(x = marginal$x), i)

      # Start the title at the left edge of the expanded panel.
      axisTitles[[i]] <- inCell(data.frame(
        x = min(xBreaks) - .05 * diff(range(xBreaks)), y = mean(range(yBreaks)),
        label = if (displayDensity) gettext("Density") else gettext("Counts")
      ), i)
    } else {
      points[[i]] <- inCell(pair, i)
      yBreaks <- marginals[[row]]$breaks
      lineX <- range(xBreaks)
      coefficients <- stats::lm.fit(cbind(1, pair$x), pair$y)$coefficients
      lineY <- coefficients[1L] + coefficients[2L] * lineX
      if (all(is.finite(lineY))) {
        yLimits <- range(pretty(dataset[[variables[row]]]), lineY)
        if (min(yLimits) <= min(yBreaks) || max(yLimits) >= max(yBreaks))
          yBreaks <- jaspGraphs::getPrettyAxisBreaks(yLimits)
        fits[[i]] <- inCell(data.frame(x = lineX, y = lineY), i)
      }
    }

    yScale <- if (row == col && displayDensity) {
      ggplot2::scale_y_continuous(breaks = yBreaks, limits = range(yBreaks), labels = NULL,
                                  guide = ggplot2::guide_axis(theme = ggplot2::theme(axis.ticks.y = ggplot2::element_blank())))
    } else {
      ggplot2::scale_y_continuous(breaks = yBreaks, limits = range(yBreaks))
    }
    yScales[[i]] <- facetScale(row, col, yScale)
  }

  plot <- ggplot2::ggplot()
  if (any(lengths(bars) > 0L))
    plot <- plot + ggplot2::geom_rect(
      data = do.call(rbind, bars), ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = ymax),
      fill = "grey", colour = "black", linewidth = .5
    )
  if (any(lengths(points) > 0L))
    plot <- plot + jaspGraphs::geom_point(data = do.call(rbind, points), mapping = ggplot2::aes(x, y))
  if (any(lengths(fits) > 0L))
    plot <- plot + ggplot2::geom_line(data = do.call(rbind, fits), ggplot2::aes(x, y), linewidth = .7)
  if (rugs && any(valid))
    plot <- plot + ggplot2::geom_rug(data = do.call(rbind, rugMarks), ggplot2::aes(x), sides = "b")
  if (displayDensity && any(valid))
    plot <- plot + ggplot2::geom_line(data = do.call(rbind, densities), ggplot2::aes(x, y), linewidth = .7)
  if (any(valid)) {
    plot <- plot + jaspGraphs::geom_rangeframe(data = cells[valid, ])
    plot <- plot + ggplot2::geom_text(
      data = do.call(rbind, axisTitles), ggplot2::aes(x, y, label = label),
      angle = 90, vjust = if (displayDensity) -1.7 else -4.5, size = .85 * font / ggplot2::.pt
    )
  }
  if (any(!valid))
    plot <- plot + ggplot2::geom_text(
      data = do.call(rbind, messages), ggplot2::aes(x, y, label = label), size = .34 * font
    )

  plot <- plot +
    # The diagonal has its own y scale for counts or density. The fitted line
    # can also extend individual scatterplot ranges.
    ggh4x::facet_grid2(rows = ggplot2::vars(rowVariable), cols = ggplot2::vars(colVariable),
                      scales = "free", independent = "all", axes = "all", switch = "y",
                      drop = FALSE, render_empty = FALSE) +
    ggh4x::facetted_pos_scales(x = xScales, y = yScales) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    jaspGraphs::themeJaspRaw(fontsize = .85 * font) +
    ggplot2::theme(
      strip.placement = "outside",
      strip.text.x.top = ggplot2::element_text(size = 1.07 * font, margin = ggplot2::margin(6, 0, 12, 0)),
      strip.text.y.left = ggplot2::element_text(size = 1.07 * font, angle = 90, margin = ggplot2::margin(0, 38, 0, 8)),
      panel.spacing = grid::unit(13, "pt"),
      plot.margin = ggplot2::margin(8, 10, 4, 5)
    )

  class(plot) <- c("jaspDescriptivesCorrelationMatrix", class(plot))
  plot
}

getPlotEditingOptions.jaspDescriptivesCorrelationMatrix <- function(graph) {
  jaspGraphs:::plotEditingOptionsError(
    gettext("This plot cannot be edited because it consists of multiple smaller figures.", domain = "R-jaspGraphs")
  )
}

plotEditing.jaspDescriptivesCorrelationMatrix <- function(graph, newOptions) {
  options <- getPlotEditingOptions.jaspDescriptivesCorrelationMatrix(graph)
  stop(options$reasonNotEditable, call. = FALSE)
}
