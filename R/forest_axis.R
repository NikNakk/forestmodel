forest_axis_limits <- function(x, xmin, xmax, limits, line_x, exclude_infinite_cis) {
  if (!is.null(limits)) {
    if (!is.numeric(limits) || length(limits) != 2L ||
        any(!is.finite(limits)) || limits[1] >= limits[2]) {
      stop("limits must be two finite increasing values on the coefficient scale")
    }
    return(limits)
  }
  finite_rows <- is.finite(x) & is.finite(xmin) & is.finite(xmax)
  values <- if (exclude_infinite_cis && any(finite_rows)) {
    c(xmin[finite_rows], xmax[finite_rows])
  } else c(xmin, xmax)
  values <- values[is.finite(values)]
  if (!length(values)) values <- x[is.finite(x)]
  values <- c(values, line_x[is.finite(line_x)])
  if (!length(values)) values <- c(-1, 1)
  limits <- range(values)
  if (diff(limits) == 0) limits <- limits + c(-1, 1) * max(1, abs(limits[1]) * .05)
  limits
}

forest_axis_breaks <- function(limits, trans) {
  if (identical(trans, exp)) {
    log10_limits <- limits / log(10)
    # axisTicks(log=TRUE) internally exponentiates; for an extreme
    # range use sparse, directly calculated log-scale ticks instead.
    if (any(abs(log10_limits) > 300) || diff(log10_limits) > 100) {
      ticks <- pretty(log10_limits, n = 5) * log(10)
    } else {
      ticks <- tryCatch(log(grDevices::axisTicks(log10_limits, TRUE)),
                        error = function(e) pretty(limits, n = 5))
    }
  } else {
    ticks <- tryCatch(grDevices::axisTicks(limits, FALSE),
                      error = function(e) pretty(limits, n = 5))
  }
  ticks <- ticks[is.finite(ticks) & ticks >= limits[1] & ticks <= limits[2]]
  if (!length(ticks)) ticks <- limits
  ticks
}

forest_axis_labels <- function(breaks, trans) {
  labels <- sprintf("%g", trans(breaks))
  if (identical(trans, exp)) {
    extreme <- !is.finite(exp(breaks)) | exp(breaks) == 0
    labels[extreme] <- paste0("10^", format(round(breaks[extreme] / log(10), 1), trim = TRUE))
  }
  labels
}

forest_errorbarh <- function(mapping, data, ..., height) {
  if (utils::packageVersion("ggplot2") >= "3.3.0") {
    ggplot2::geom_errorbar(mapping = mapping, data = data, ..., width = height, orientation = "y")
  } else {
    ggplot2::geom_errorbarh(mapping = mapping, data = data, ..., height = height)
  }
}
