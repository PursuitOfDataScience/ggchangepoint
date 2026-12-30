#' Coerce a time series object to values plus a time index
#'
#' Detection itself runs on positions (every wrapped engine assumes an
#' equally spaced sequence), but real series carry dates, and reporting a
#' changepoint as "index 147" when the data are monthly rainfall is an
#' unnecessary translation step for the user. \code{as_cpt_series()} is the
#' one place that separates the two: it pulls the numeric values out of a
#' \code{ts}, \code{xts}, \code{zoo}, \code{tsibble} or data frame and
#' returns the time index alongside them, so \code{\link{cpt_detect}()} can
#' detect on positions and report on dates.
#'
#' @param x A numeric vector or matrix, or a \code{ts}/\code{mts},
#'   \code{xts}, \code{zoo} or \code{tsibble} object. The \code{xts},
#'   \code{zoo} and \code{tsibble} paths need those packages installed
#'   (they are \code{Suggests}).
#' @param index Optional explicit index, one value per observation. Overrides
#'   any index carried by \code{x}, and is the way to attach dates to a plain
#'   numeric vector.
#' @param check_regular Warn when the index is not equally spaced? Defaults
#'   to \code{TRUE}. Every engine in the package assumes equal spacing, so an
#'   irregular index means the positions the engine sees are not the times
#'   the user means. Monthly, quarterly and yearly dates count as equally
#'   spaced, although the months differ in length.
#'
#' @return A list with components \code{values} (a numeric vector, or a
#'   matrix for multivariate input), \code{index} (the time index, or
#'   \code{NULL} when there is none), \code{index_label} (a name for the
#'   x axis) and \code{frequency} (the seasonal frequency a \code{ts}
#'   carried, or \code{NULL}; \code{\link{cpt_detect}()} hands this to
#'   the engines that need one, such as \code{\link{bfast_wrapper}()}).
#' @export
#' @examples
#' as_cpt_series(1:10)$index
#' s <- as_cpt_series(1:10, index = as.Date("2020-01-01") + 0:9)
#' s$index
#' @family result class
as_cpt_series <- function(x, index = NULL, check_regular = TRUE) {
  validate_flag(check_regular, "check_regular")
  refuse_special_values(x)
  label <- "Index"
  # A `ts` is the only input class here that states its seasonal frequency,
  # and it is the input bfast_wrapper()'s documentation tells the user to
  # pass for exactly that reason. Reducing the series to a bare vector threw
  # it away, so cpt_detect(monthly_ts, method = "bfast") silently refitted
  # at the wrapper's default of 12. Record it and let the dispatcher hand it
  # on. (xts/zoo and tsibble describe spacing rather than seasonality, so
  # there is nothing equivalent to read off them.)
  freq <- NULL

  if (inherits(x, "tbl_ts")) {
    parts <- tsibble_parts(x)
    values <- parts$values
    carried <- parts$index
    label <- parts$label
  } else if (inherits(x, c("xts", "zoo"))) {
    if (!requireNamespace("zoo", quietly = TRUE)) {
      cpt_abort("Package 'zoo' is required to read a ", class(x)[1],
                " object. Install it with install.packages('zoo').",
                class = "engine_missing")
    }
    values <- zoo::coredata(x)
    carried <- zoo::index(x)
    label <- "Time"
  } else if (stats::is.ts(x)) {
    values <- if (is.matrix(x)) unclass(x)[, , drop = FALSE] else as.numeric(x)
    carried <- as.numeric(stats::time(x))
    label <- "Time"
    f <- stats::frequency(x)
    if (length(f) == 1L && is.finite(f) && f > 1) freq <- f
  } else {
    values <- x
    carried <- NULL
  }

  if (is.matrix(values) && ncol(values) == 1L) {
    values <- as.numeric(values[, 1])
  } else if (!is.matrix(values) && !is.data.frame(values)) {
    values <- coerce_series_values(values)
  }

  idx <- index %||% carried
  n <- if (is.matrix(values) || is.data.frame(values)) {
    nrow(as.matrix(values))
  } else {
    length(values)
  }
  if (!is.null(idx)) {
    validate_index(idx, n)
    check_index_usable(idx, check_regular = check_regular)
    if (!is.null(index)) label <- "Index"
  }

  list(values = values, index = idx, index_label = label, frequency = freq)
}

# Internal: pull values + index out of a tsibble without importing it.
#' @noRd
tsibble_parts <- function(x) {
  if (!requireNamespace("tsibble", quietly = TRUE)) {
    cpt_abort("Package 'tsibble' is required to read a tsibble. ",
              "Install it with install.packages('tsibble').",
              class = "engine_missing")
  }
  keys <- tsibble::key_vars(x)
  if (length(keys) > 0) {
    cpt_abort("`x` is a keyed tsibble (key: ", paste(keys, collapse = ", "),
              "), which holds several series. Detection runs on one series at a ",
              "time: split it first, or use cpt_batch() for the whole panel.",
              class = "bad_argument")
  }
  idx_var <- tsibble::index_var(x)
  measures <- setdiff(names(x), idx_var)
  num <- measures[vapply(measures, function(v) is.numeric(x[[v]]),
                         logical(1))]
  if (length(num) == 0) {
    cpt_abort("The tsibble has no numeric measurement column to detect on.",
              class = "bad_type")
  }
  values <- if (length(num) == 1L) {
    as.numeric(x[[num]])
  } else {
    as.matrix(as.data.frame(x)[, num, drop = FALSE])
  }
  list(values = values, index = x[[idx_var]], label = idx_var)
}

# Internal: an index labels the x axis and is used to translate changepoint
# positions back to the user's own scale, so it has to be usable for both.
# NAs and out-of-order values are refused; unequal spacing is only warned
# about, because a user may legitimately want dates on the axis of a series
# they know is (near enough) regular.
#' @noRd
check_index_usable <- function(idx, check_regular = TRUE) {
  if (anyNA(idx)) {
    cpt_abort("`index` must not contain NA.", class = "bad_argument")
  }
  if (is.factor(idx) && !is.ordered(idx)) {
    # A factor's codes are LEVEL positions -- alphabetical unless the caller
    # set `levels` -- so ordering them says nothing about whether the index
    # increases in time. `factor(month.abb)` has codes 5, 4, 8, 1, 9, ...
    # and was refused as "not non-decreasing" while the very same labels as
    # a character vector were accepted. An unordered factor is a set of
    # labels and is checked like one; an ORDERED factor does carry its order
    # in its codes, so it keeps the checks below.
    return(invisible(TRUE))
  }
  num <- suppressWarnings(as.numeric(idx))
  if (anyNA(num)) {
    # A non-numeric, non-time index (e.g. character labels) cannot be checked
    # for ordering or spacing, but it can still label an axis.
    return(invisible(TRUE))
  }
  if (is.unsorted(num, strictly = FALSE)) {
    cpt_abort("`index` must be non-decreasing: the series is a sequence in ",
               "time, ", "and detection runs on its order.",
              class = "bad_argument")
  }
  if (isTRUE(check_regular) && length(num) > 2) {
    if (max(num) > min(num) && !equally_spaced(idx, num)) {
      # The advice used to be "pass `check_regular = FALSE`", an argument
      # of as_cpt_series() alone: through cpt_detect() it reached the
      # engine as "unused argument". Muffling by class works from every
      # function that raises this.
      cpt_warn("`index` is not equally spaced. Every engine in this package ",
               "assumes equal spacing, so detection runs on observation ",
               "positions and the index only labels them. To silence this, ",
               "wrap the call in `suppressWarnings(..., classes = ",
               "\"ggchangepoint_irregular_index\")`.",
               class = "irregular_index")
    }
  }
  invisible(TRUE)
}

# Internal: does the index advance by one step throughout? Equal numbers of
# days or seconds, to within the rounding of the numbers themselves (ten
# readings a second are not a tenth apart to six decimals in a timestamp),
# or equal steps on the calendar: a month is 28 to 31 days, and a day at
# local midnight 23 to 25 hours. Those all drew the "not equally spaced"
# warning, which monthly data should never see.
#' @noRd
equally_spaced <- function(idx, num) {
  gaps <- diff(num)
  step <- stats::median(gaps)
  tol <- max(1e-6 * abs(step), 8 * .Machine$double.eps * max(abs(num)))
  if (all(abs(gaps - step) <= tol)) return(TRUE)
  if (!inherits(idx, c("Date", "POSIXt"))) return(FALSE)
  lt <- as.POSIXlt(idx)
  same <- function(v) all(v == v[1])
  if (!same(round(lt$hour * 3600 + lt$min * 60 + lt$sec, 3))) return(FALSE)
  day <- as.Date(lt)
  if (same(as.numeric(diff(day)))) return(TRUE)
  months <- diff(12 * lt$year + lt$mon)
  month_end <- as.POSIXlt(day + 1)$mday == 1L
  (same(lt$mday) || all(month_end)) && same(months) && months[1] > 0
}

# Internal: attach a time index to a finished ggcpt object. Positions stay
# canonical -- `$data$index` remains 1..n and `$changepoints$cp` remains a
# position -- and the original scale is added alongside, so nothing that
# reads the old contract changes behaviour.
#' @noRd
attach_index <- function(res, index, label = "Index") {
  if (is.null(index)) return(res)
  n <- nrow(res$data)
  if (length(index) != n) {
    # Silently dropping it left the caller with a result that plots in
    # positions and a plausible reason to think the index had been used.
    # Every other optional slot reports a length mismatch by name.
    cpt_warn("`index` has ", length(index), " value(s) for a series of ",
             "length ", n, ", so it is ignored: the result reports and plots ",
             "observation positions. Pass one index value per observation.",
             class = "argument_ignored")
    return(res)
  }
  res$index <- index
  res$index_label <- label
  res$data$index_value <- index
  if (nrow(res$changepoints) > 0) {
    cp <- res$changepoints$cp
    res$changepoints$cp_index <- index[pmax(pmin(cp, n), 1L)]
    # Keep cp_index next to cp rather than after the engine's extra columns.
    nm <- names(res$changepoints)
    ord <- c("cp", "cp_index", setdiff(nm, c("cp", "cp_index")))
    res$changepoints <- res$changepoints[, ord, drop = FALSE]
  } else {
    res$changepoints$cp_index <- index[0]
  }
  if (!is.null(res$data_wide)) {
    res$data_wide$index_value <- index
  }
  if (!is.null(res$regions) && nrow(res$regions) > 0) {
    res$regions$start_index <- index[pmax(pmin(res$regions$start, n), 1L)]
    res$regions$end_index <- index[pmax(pmin(res$regions$end, n), 1L)]
  }
  res
}

# Internal: the x-axis values a plot should use, in priority order --
# an explicit argument, then the index carried on the object, then position.
#' @noRd
plot_index <- function(object, index = NULL) {
  index %||% object$index %||% object$data$index
}

# Internal: the typical distance between neighbours on a time axis, in the
# axis's own units (days for dates, seconds for date-times). Bars one unit
# wide are right for positions 1..n and twelve times too wide on a monthly
# `ts`, whose observations are 1/12 apart.
#' @noRd
index_step <- function(idx) {
  num <- suppressWarnings(as.numeric(idx))
  gaps <- diff(sort(unique(num[is.finite(num)])))
  if (length(gaps) == 0L) 1 else stats::median(gaps)
}

# Internal: the x axis of a faceted plot in which only one panel runs over
# time and the others over lags, quantiles or segment numbers. ggplot2 has
# one kind of scale per plot, so that panel is drawn on the numbers under
# its dates and this scale writes the dates back: `x` is what to draw at,
# `scale` what to add. `counts` holds the upper ends of the panels that run
# over 1, 2, ..., which get whole numbers (there is no segment 1.2).
#
# A scale's break function is handed one panel's limits, widened by a
# twentieth at each end, so a panel is recognised by the range it covers.
# The labels the time panel was given are remembered for the label
# function, which is handed breaks alone.
#' @noRd
one_time_panel <- function(idx, counts = integer(0)) {
  if (inherits(idx, c("yearmonth", "yearweek", "yearquarter"))) {
    idx <- as.Date(idx)
  }
  x <- suppressWarnings(as.numeric(idx))
  if (anyNA(x)) x <- seq_along(idx)
  dated <- inherits(idx, c("Date", "POSIXct"))
  memory <- new.env(parent = emptyenv())
  covers <- function(limits, ends) {
    room <- 0.1 * max(diff(ends), 1)
    limits[1L] <= ends[1L] && limits[2L] >= ends[2L] &&
      limits[1L] >= ends[1L] - room && limits[2L] <= ends[2L] + room
  }
  breaks <- function(limits) {
    limits <- range(as.numeric(limits))
    if (anyNA(limits)) return(NULL)
    if (dated && covers(limits, range(x))) {
      b <- pretty(idx[1L] + (limits - x[1L]), n = 3)
      memory$at <- as.numeric(b)
      memory$label <- attr(b, "labels") %||% format(b)
      return(memory$at)
    }
    b <- pretty(limits)
    whole <- any(vapply(counts, function(k) covers(limits, c(1, k)), NA))
    if (whole) unique(round(b)) else b
  }
  labels <- function(b) {
    k <- match(b, memory$at)
    if (length(b) && !anyNA(k[!is.na(b)])) return(memory$label[k])
    vapply(b, function(v) if (is.na(v)) NA_character_ else format(v), "")
  }
  list(x = x, scale = ggplot2::scale_x_continuous(breaks = breaks,
                                                  labels = labels))
}

# Internal: does ggplot2 accept this axis for a raster, which is one image
# and needs its columns the same distance apart? The rule is ggplot2's own.
#' @noRd
raster_ready <- function(v) {
  if (is.factor(v) || is.character(v)) return(TRUE)
  gaps <- diff(sort(unique(as.numeric(v))))
  length(gaps) < 2L || !any(abs(diff(gaps)) > sqrt(.Machine$double.eps))
}

# Internal: the cells of a heatmap over one or two time axes, for a plot
# whose `x` (and `y`) aesthetics are `x` and `y` here. On monthly dates, 28
# to 31 days apart, geom_raster() moved the cells and warned that it had, so
# an uneven axis gets tiles instead: each reaches half way to its
# neighbours, which leaves neither gaps nor overlaps.
#' @noRd
heat_cells <- function(x, y = NULL) {
  even <- c(raster_ready(x), is.null(y) || raster_ready(y))
  if (all(even)) return(ggplot2::geom_raster(na.rm = TRUE))
  cells <- function(v) {
    num <- as.numeric(v)
    at <- sort(unique(num))
    mid <- (at[-1L] + at[-length(at)]) / 2
    lo <- c(2 * at[1L] - mid[1L], mid)
    hi <- c(mid, 2 * at[length(at)] - mid[length(mid)])
    i <- match(num, at)
    # Centred between its edges and not on the observation, which is what
    # lets a tile be wider on one side.
    list(centre = v + ((lo + hi) / 2 - at)[i], width = (hi - lo)[i])
  }
  cx <- if (even[1L]) list(centre = x, width = index_step(x)) else cells(x)
  mapping <- if (even[2L]) {
    ggplot2::aes(x = !!cx$centre, width = !!cx$width)
  } else {
    cy <- cells(y)
    ggplot2::aes(x = !!cx$centre, width = !!cx$width,
                 y = !!cy$centre, height = !!cy$width)
  }
  ggplot2::geom_tile(mapping, na.rm = TRUE)
}

# Internal: the x-axis label matching plot_index().
#' @noRd
plot_index_label <- function(object, index = NULL) {
  if (!is.null(index)) return("Index")
  if (!is.null(object$index)) return(object$index_label %||% "Time")
  "Index"
}

# Internal: resolve a column selector (bare symbol, string, or position)
# against a data frame. Used by cpt_detect()'s data-frame interface, which
# takes `y` and `index` as column selections rather than vectors.
#' @noRd
df_column <- function(df, expr, arg_name, env) {
  if (is.null(expr)) return(NULL)
  # A bare symbol names a column; anything else is evaluated in the caller's
  # frame first (so a variable holding a column name, or a literal string or
  # position, all work).
  if (is.symbol(expr)) {
    nm <- as.character(expr)
    if (nm %in% names(df)) return(df[[nm]])
    val <- tryCatch(eval(expr, env), error = function(e) NULL)
    if (is.null(val)) {
      cpt_abort("`", arg_name, " = ", nm, "`: no column called \"", nm,
                "\" in the data frame (columns: ",
                paste(names(df), collapse = ", "), ").", class = "bad_argument")
    }
  } else {
    val <- eval(expr, df, env)
  }
  if (length(val) == 1L && (is.character(val) || is.numeric(val)) &&
      nrow(df) != 1L) {
    # A name or position selecting a column, rather than a length-1 series.
    # The `nrow(df) != 1` guard matters: in a one-row frame a legitimate
    # value could also be a valid column position, and reading it as one
    # would silently return the wrong column. A one-row frame is not a
    # series anyway -- validate_data() rejects it with a clear message.
    if (is.character(val) && val %in% names(df)) return(df[[val]])
    if (is.numeric(val) && val >= 1 && val <= ncol(df) && val %% 1 == 0) {
      return(df[[as.integer(val)]])
    }
  }
  if (length(val) != nrow(df)) {
    cpt_abort("`", arg_name, "` must select a column of the data frame, or be ",
               "a ", "vector with one value per row (", nrow(df),
              "); got length ", length(val), ".", class = "bad_argument")
  }
  val
}
