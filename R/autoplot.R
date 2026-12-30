#' Autoplot a ggcpt object
#'
#' Renders a changepoint detection result as a ggplot. The raw series is drawn
#' as a line (with optional points), changepoints are shown as vertical lines,
#' and (optionally) fitted segment levels, the engine's fitted signal, and
#' changepoint-location confidence intervals are overlaid. Multivariate
#' results (from \code{ecp}, \code{inspect}, \code{geomcp}, ...) are drawn as
#' faceted small-multiples with shared changepoint rules, or as a heatmap
#' when there are more than 24 coordinates.
#'
#' @param object A \code{ggcpt} object.
#' @param show_segments Logical. Whether to draw the fitted segment means.
#'   Defaults to \code{FALSE}.
#' @param show_ci Logical. Whether to draw confidence intervals for
#'   changepoint locations, when the engine provides them (columns
#'   \code{ci_lower}/\code{ci_upper} on the changepoints tibble, supplied by
#'   the engines \code{\link{cpt_methods}()} marks in its \code{ci} column:
#'   \code{smuce}, \code{hsmuce}, \code{strucchange}, \code{segmented},
#'   \code{mcp}, \code{bfast} and \code{taylor}). \code{nsp} is marked there as
#'   well but is not drawn by this argument: it reports
#'   \code{region_start}/\code{region_end} rather than an interval around an
#'   estimate, which \code{show_regions} draws. Drawn as horizontal whiskers
#'   near the bottom of the panel. Defaults to \code{FALSE}.
#' @param show_fit Logical. Whether to draw the engine's fitted signal (the
#'   \code{fitted} column of \code{$data}, provided by the engines
#'   \code{\link{cpt_methods}()} marks in its \code{fitted} column:
#'   \code{smuce}, \code{hsmuce}, \code{cpop}, \code{bcp}, \code{bocpd}
#'   (a causal running mean), \code{beast}, \code{decafs},
#'   \code{segmented}, \code{envcpt}, \code{mcp}, \code{bfast} and
#'   \code{gfpop}, plus every formula fit). Defaults to \code{FALSE}.
#' @param show_regions Logical. Whether to draw the \code{regions} slot:
#'   the significance regions of \code{\link{nsp_wrapper}()} (each band
#'   contains at least one changepoint at the stated global level; it is
#'   not a confidence interval around a point estimate) or the anomalies of
#'   \code{\link{capa_wrapper}()} (collective anomalies shaded, point
#'   anomalies ringed; for a multivariate result, on the coordinates they
#'   affect). Defaults to \code{TRUE} when the result carries regions, and
#'   is ignored otherwise.
#' @param cptline_alpha Alpha for changepoint lines. Defaults to \code{1}.
#' @param cptline_color Color for changepoint lines. Defaults to \code{"blue"}.
#' @param cptline_type Linetype for changepoint lines. Defaults to \code{"solid"}.
#' @param cptline_linewidth Linewidth for changepoint lines. Defaults to \code{0.5}.
#' @param show_points Logical. Whether to draw data points. Defaults to
#'   \code{TRUE} for a single series of up to 500 observations, and to
#'   \code{FALSE} for a longer or a multivariate one.
#' @param show_line Logical. Whether to draw the line. Defaults to \code{TRUE}.
#' @param index Optional vector of x-axis values (e.g. dates) of the same
#'   length as the series. Defaults to the time index carried by the result
#'   (see the \code{index} argument of \code{\link{cpt_detect}()}), and to
#'   the observation position when there is none.
#' @param labels Optional \code{\link{cpt_labels}()} tibble. When supplied,
#'   the labelled regions are shaded behind the series and coloured by the
#'   outcome \code{\link{cpt_label_error}()} gives them (correct, false
#'   positive, false negative), so scoring a segmentation against expert
#'   labels becomes a picture rather than a table. Not drawn for a
#'   multivariate result, which warns instead.
#' @param type Which view to draw. \code{"series"} (default) is the series
#'   with its changepoints; \code{"heatmap"} is a multivariate result with
#'   one row per coordinate, each in its own noise standard deviations from
#'   its median, and is what a result of more than 24 coordinates draws
#'   unless \code{type = "series"} is asked for; \code{"statistic"} and
#'   \code{"path"} delegate
#'   to \code{\link{ggcpt_statistic}()} and
#'   \code{\link{ggcpt_solution_path}()}, which error with the list of
#'   supporting engines when this one does not expose the internals.
#'   \code{"scale_space"} delegates to \code{\link{ggcpt_scale_space}()},
#'   which needs nothing from the engine: it sweeps a multiscale detector
#'   over the same series, so it draws for any result. \code{"diagnostics"}
#'   is the residual check of the fit in four panels: the residuals with the
#'   segment boundaries (structure left behind), their autocorrelation per
#'   segment (the independence most engines assume), a normal Q-Q plot per
#'   segment (the Gaussian cost) and the spread of each segment (a constant
#'   variance); \code{\link{cpt_gof}()} gives the same checks as numbers.
#'   For a multivariate result it draws one coordinate, the first unless
#'   \code{coordinate} names another.
#'   \code{"counterfactual"} draws the series against the segment before
#'   each change carried forward (\code{\link{cpt_counterfactual}()}),
#'   \code{"attribution"} the coordinates certified to have changed at each
#'   changepoint of a multivariate result (\code{\link{cpt_attribute}()}),
#'   and \code{"distance"} the matrix of distances between observations with
#'   the segments outlined: the distances a \code{\link{kernel_wrapper}()}
#'   fit was given, and Euclidean ones for any other result. A segment that
#'   holds together is a pale square on the diagonal, and a pale rectangle
#'   off it joins two segments that are alike.
#' @param ... Unknown arguments are ignored with a warning, except when
#'   \code{type} is not \code{"series"}, in which case they are passed to
#'   the delegate.
#'
#' @return A ggplot object.
#' @seealso \code{\link{ggcpt_plot_methods}} for the base \code{plot()}
#'   methods that delegate here, and \code{\link{theme_ggcpt}()} and
#'   \code{\link{geom_changepoint}()} for restyling and re-assembling the
#'   layers by hand.
#' @importFrom ggplot2 autoplot
#' @export
#' @examples
#' set.seed(2026)
#' fit <- cpt_detect(c(rnorm(60), rnorm(60, 3), rnorm(60)), method = "pelt")
#' ggplot2::autoplot(fit)
#' ggplot2::autoplot(fit, type = "diagnostics")
#'
#' # a dated series draws its dates
#' dated <- cpt_detect(Nile, method = "pelt", change_in = "meanvar")
#' ggplot2::autoplot(dated)
autoplot.ggcpt <- function(object,
                           show_segments = FALSE,
                           show_ci = FALSE,
                           show_fit = FALSE,
                           show_regions = NULL,
                           cptline_alpha = 1,
                           cptline_color = "blue",
                           cptline_type = "solid",
                           cptline_linewidth = 0.5,
                           show_points = NULL,
                           show_line = TRUE,
                           index = NULL,
                           labels = NULL,
                           type = c("series", "statistic", "path",
                                    "scale_space", "diagnostics",
                                    "counterfactual", "attribution",
                                    "distance", "heatmap"),
                           ...) {

  # A panel each is a sliver past two dozen coordinates, and a 20 x 20
  # covariance series has 400: those are drawn as a heatmap, unless the
  # panels were asked for.
  type <- if (missing(type) && n_coordinates(object) > 24L) "heatmap" else
    cpt_match_arg(type)
  if (!type %in% c("series", "heatmap")) {
    return(switch(type,
      statistic = ggcpt_statistic(object, ...),
      path = ggcpt_solution_path(object, ...),
      scale_space = ggcpt_scale_space(object, ...),
      diagnostics = autoplot_diagnostics(object, ...),
      counterfactual = autoplot(cpt_counterfactual(object, ...)),
      attribution = autoplot(cpt_attribute(object, ...)),
      distance = autoplot_distance(object, index = index, ...)
    ))
  }

  data_vec <- object$data$value
  if (length(data_vec) == 0) {
    cpt_abort("Cannot autoplot an empty ggcpt object (no data).",
              class = "input_error")
  }
  validate_flag(show_segments, "show_segments")
  validate_flag(show_ci, "show_ci")
  validate_flag(show_fit, "show_fit")
  validate_flag(show_line, "show_line")
  validate_flag(show_regions, "show_regions", allow_null = TRUE)
  validate_flag(show_points, "show_points", allow_null = TRUE)
  if (is.null(show_points)) {
    show_points <- if (n_coordinates(object) > 1L) !show_line else
      length(data_vec) <= 500
  }
  # Regions are the inferential object for the methods that produce them, so
  # a result that carries them draws them unless told not to.
  if (is.null(show_regions)) {
    show_regions <- !is.null(object$regions) && nrow(object$regions) > 0
  }

  # Multivariate results render as faceted small-multiples. Count the
  # coordinate columns rather than the frame's width: `data_wide` also
  # carries `index`, and (when the result has a time index) `index_value`.
  if (n_coordinates(object) > 1) {
    # `labels` and unknown arguments too: the univariate path warns about
    # an argument it cannot use ("Ignoring unknown argument(s)"), and this
    # one dropped both without a word.
    extra <- list(...)
    if (length(extra) > 0) {
      cpt_warn("Ignoring unknown argument(s): ",
               paste(names(extra), collapse = ", "), class = "argument_ignored")
    }
    unsupported <- c(show_segments = isTRUE(show_segments),
                     show_ci = isTRUE(show_ci),
                     show_fit = isTRUE(show_fit),
                     labels = !is.null(labels))
    if (any(unsupported)) {
      cpt_warn("Ignoring ", paste(names(unsupported)[unsupported],
               collapse = ", "),
" for multivariate results.", class = "argument_ignored")
    }
    draw <- if (type == "heatmap") autoplot_ggcpt_heatmap else
      autoplot_ggcpt_mv
    return(draw(object,
                cptline_alpha = cptline_alpha,
                cptline_color = cptline_color,
                cptline_type = cptline_type,
                cptline_linewidth = cptline_linewidth,
                index = index, show_line = show_line,
                show_points = show_points, show_regions = show_regions))
  }
  if (type == "heatmap") {
    cpt_abort("`type = \"heatmap\"` draws one row per coordinate, and this ",
              "result has a single series.", class = "wrong_dimension")
  }

  # x-axis values: an explicit argument, then the index the result carries,
  # then the observation position.
  idx_vals <- plot_index(object, index)
  x_lab <- plot_index_label(object, index)

  p <- ggcptplot_internal(
    data = data_vec,
    result = object$changepoints,
    cptline_alpha = cptline_alpha,
    cptline_color = cptline_color,
    cptline_type = cptline_type,
    cptline_linewidth = cptline_linewidth,
    index = idx_vals,
    show_points = show_points,
    show_line = show_line,
    ...
  )

  if (!is.null(labels)) {
    err <- cpt_label_error(object, labels)
    if (nrow(err) > 0) {
      lab_df <- tibble::tibble(
        xmin = idx_vals[pmax(1L, pmin(err$start, length(idx_vals)))],
        xmax = idx_vals[pmax(1L, pmin(err$end, length(idx_vals)))],
        status = err$status
      )
      # Drawn beneath everything else, like the regions below.
      #
      # Prepending by assigning to `p$layers` is the only way ggplot2 offers
      # to put a layer UNDER the ones already added -- `+` always appends.
      # It reaches into the plot object, and ggplot2 4.0.0 replaced that
      # object with S7: `$` still works through compatibility shims, which
      # the release notes say are expected to be phased out. So this and the
      # regions block below are the two places that will need revisiting
      # when the shims go; nothing else in the package touches `$layers`.
      p$layers <- c(
        list(geom_cpt_label(ggplot2::aes(xmin = xmin, xmax = xmax,
                                         fill = status),
                            data = lab_df)),
        p$layers
      )
      p <- p + scale_fill_cpt_label(name = "Label")
    }
  }

  if (isTRUE(show_regions)) {
    if (is.null(object$regions) || nrow(object$regions) == 0) {
      cpt_warn("`show_regions = TRUE` but this result carries no regions; ",
               "nsp (significance regions) and capa (anomalous windows) are ",
               "the methods that produce them.",
               class = "argument_ignored")
    } else {
      reg <- object$regions
      # A point anomaly (capa) is one observation, so it is marked on the
      # series rather than shaded: a band from an index to itself has no
      # width to draw.
      is_point <- if ("type" %in% names(reg)) reg$type %in% "point" else
        rep(FALSE, nrow(reg))
      band <- reg[!is_point, , drop = FALSE]
      reg_df <- tibble::tibble(
        xmin = idx_vals[band$start],
        xmax = idx_vals[band$end]
      )
      # Drawn first so the series and the rules stay on top of the shading.
      p$layers <- c(
        list(ggplot2::geom_rect(
          data = reg_df,
          ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
          inherit.aes = FALSE, fill = cptline_color, alpha = 0.18
        )),
        p$layers
      )
      if (any(is_point)) {
        pos <- reg$start[is_point]
        pt_df <- tibble::tibble(x = idx_vals[pos],
                                y = object$data$value[pos])
        p <- p + ggplot2::geom_point(
          data = pt_df, ggplot2::aes(x = x, y = y), inherit.aes = FALSE,
          shape = 21, size = 3.2, stroke = 1, colour = cptline_color,
          fill = NA, na.rm = TRUE)
      }
    }
  }

  if (isTRUE(show_segments) && nrow(object$segments) > 0) {
    seg_data <- object$segments
    seg_df <- tibble::tibble(
      x = idx_vals[seg_data$start],
      xend = idx_vals[seg_data$end],
      y = seg_data$param_estimate
    )
    p <- p + ggplot2::geom_segment(
      data = seg_df,
      ggplot2::aes(x = x, xend = xend, y = y, yend = y),
      inherit.aes = FALSE,
      color = "darkred", linewidth = 1, na.rm = TRUE
    )
  }

  if (isTRUE(show_fit)) {
    if (!"fitted" %in% names(object$data)) {
      cpt_warn("`show_fit = TRUE` but this result carries no fitted signal; ",
               "engines providing one include smuce, decafs, cpop, ",
               "segmented, bcp, and beast.", class = "argument_ignored")
    } else {
      fit_df <- tibble::tibble(x = idx_vals,
                               y = object$data[["fitted"]])
      p <- p + ggplot2::geom_line(
        data = fit_df, ggplot2::aes(x = x, y = y),
        inherit.aes = FALSE, color = "darkred", linewidth = 0.9,
        na.rm = TRUE
      )
    }
  }

  if (isTRUE(show_ci)) {
    cp_tbl <- object$changepoints
    if (!all(c("ci_lower", "ci_upper") %in% names(cp_tbl))) {
      cpt_warn("`show_ci = TRUE` but this result carries no ",
               "ci_lower/ci_upper columns; engines providing them include ",
               "smuce, hsmuce, strucchange, and segmented.",
               class = "argument_ignored")
    } else if (nrow(cp_tbl) > 0) {
      rng <- range(data_vec, na.rm = TRUE)
      y_ci <- rng[1] - 0.08 * max(diff(rng), 1)
      ci_df <- tibble::tibble(x = idx_vals[cp_tbl$cp],
                              xmin = idx_vals[cp_tbl$ci_lower],
                              xmax = idx_vals[cp_tbl$ci_upper],
                              y = y_ci)
      p <- p + ggplot2::geom_errorbar(
        data = ci_df,
        ggplot2::aes(xmin = xmin, xmax = xmax, y = y),
        inherit.aes = FALSE, orientation = "y",
        width = 0.03 * max(diff(rng), 1),
        color = cptline_color, linewidth = 0.6
      ) + ggplot2::geom_point(
        data = ci_df, ggplot2::aes(x = x, y = y),
        inherit.aes = FALSE, color = cptline_color, size = 1.2
      )
    }
  }

  with_alt(
    p + ggplot2::labs(
      title = paste0("Changepoint Detection (", object$method, ")"),
      x = x_lab,
      y = "Value"
    ),
    cpt_alt_text(object)
  )
}

# Internal: faceted small-multiple rendering for multivariate results.
#' @noRd
autoplot_ggcpt_mv <- function(object, cptline_alpha = 1,
                              cptline_color = "blue",
                              cptline_type = "solid",
                              cptline_linewidth = 0.5,
                              index = NULL, show_line = TRUE,
                              show_points = FALSE, show_regions = FALSE) {
  wide <- object$data_wide
  vars <- setdiff(names(wide), c("index", "index_value"))
  validate_index(index, nrow(wide))
  # Honour a custom index (e.g. dates) for the x-axis when supplied; fall back
  # to the index the result carries, then to the observation position.
  x_vals <- plot_index(object, index)
  x_lab <- plot_index_label(object, index)
  # The facet column is called `coordinate` rather than `variable`. That was
  # originally a workaround: plotly::ggplotly() melts the built plot into a
  # frame that already has a column of that name, and a faceted plot using
  # it failed with "Names must be unique", which made ggcpt_interactive()
  # unusable for every multivariate result. Re-measured against the
  # installed plotly, ggplotly() now survives a facet column literally
  # named `variable`, so the collision is no longer the reason -- but
  # `coordinate` is the accurate name for what the column holds, and
  # keeping it costs nothing and cannot regress.
  long <- do.call(rbind, lapply(vars, function(v) {
    tibble::tibble(index = x_vals, value = as.numeric(wide[[v]]),
                   coordinate = v)
  }))
  long$coordinate <- factor(long$coordinate, levels = vars)
  # Asked for by name, or this many coordinates would be a heatmap.
  if (length(vars) > 24L) {
    cpt_inform("Drawing ", length(vars), " stacked panels, one per ",
               "coordinate. `type = \"heatmap\"`, the default for this many, ",
               "draws them as rows of one panel.")
  }

  p <- ggplot2::ggplot(long, ggplot2::aes(index, value))
  reg <- if (isTRUE(show_regions)) regions_by_coordinate(object, vars, x_vals)
  if (NROW(reg$band)) {
    p <- p + ggplot2::geom_rect(
      data = reg$band,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
      inherit.aes = FALSE, fill = cptline_color, alpha = 0.18)
  }
  if (isTRUE(show_line)) {
    p <- p + ggplot2::geom_line(color = "grey40", na.rm = TRUE)
  }
  if (isTRUE(show_points)) {
    p <- p + ggplot2::geom_point(color = "grey25", size = 0.9, na.rm = TRUE)
  }
  if (NROW(reg$point)) {
    p <- p + ggplot2::geom_point(
      data = reg$point, ggplot2::aes(x = xmin, y = value),
      inherit.aes = FALSE, shape = 21, size = 3.2, stroke = 1,
      colour = cptline_color, fill = NA, na.rm = TRUE)
  }
  p <- p +
    ggplot2::facet_wrap(~coordinate, scales = "free_y", ncol = 1) +
    ggplot2::labs(
      x = x_lab, y = "Value",
      title = paste0("Changepoint Detection (", object$method,
                     ", ", length(vars), " series)")
    )

  if (nrow(object$changepoints) > 0) {
    p <- p + ggplot2::geom_vline(
      xintercept = x_vals[object$changepoints$cp],
      alpha = cptline_alpha, color = cptline_color,
      linetype = cptline_type, linewidth = cptline_linewidth
    )
  }
  with_alt(p, paste0(cpt_alt_text(object), " Drawn as ", length(vars),
                     " stacked panels, one per coordinate, sharing the ",
                     "changepoint rules."))
}

# Internal: a multivariate result with one row per coordinate. Every
# coordinate is centred at its median and scaled by its noise standard
# deviation (from first differences, which the changes do not inflate), so
# that a shift reads the same on all of them; three deviations is full
# colour, as in the panel raster.
#' @noRd
autoplot_ggcpt_heatmap <- function(object, cptline_alpha = 1,
                                   cptline_color = "blue",
                                   cptline_type = "solid",
                                   cptline_linewidth = 0.5,
                                   index = NULL, show_line = TRUE,
                                   show_points = FALSE,
                                   show_regions = FALSE) {
  wide <- object$data_wide
  vars <- setdiff(names(wide), c("index", "index_value"))
  n <- nrow(wide)
  validate_index(index, n)
  x_vals <- plot_index(object, index)
  std <- vapply(vars, function(v) {
    y <- as.numeric(wide[[v]])
    s <- noise_sd(y)
    if (!is.finite(s) || s == 0) return(ifelse(is.na(y), NA_real_, 0))
    (y - stats::median(y, na.rm = TRUE)) / s
  }, numeric(n))
  d <- tibble::tibble(
    index = rep(x_vals, length(vars)),
    coordinate = factor(rep(vars, each = n), levels = rev(vars)),
    fill = pmax(pmin(as.vector(std), 3), -3))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = index, y = coordinate,
                                       fill = fill)) +
    heat_cells(d$index) +
    ggplot2::scale_fill_distiller(palette = "RdBu", limits = c(-3, 3),
                                  name = "Standardised\nvalue",
                                  na.value = "white") +
    # Labels that would print over each other are left out.
    ggplot2::scale_y_discrete(
      expand = c(0, 0), guide = ggplot2::guide_axis(check.overlap = TRUE)) +
    ggplot2::labs(x = plot_index_label(object, index), y = NULL,
                  title = paste0("Changepoint Detection (", object$method,
                                 ", ", length(vars), " series)"))
  reg <- if (isTRUE(show_regions)) regions_by_coordinate(object, vars, x_vals)
  if (NROW(reg$band)) {
    p <- p + ggplot2::geom_rect(
      data = reg$band,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = row - 0.5,
                   ymax = row + 0.5),
      inherit.aes = FALSE, fill = NA, colour = "black", linewidth = 0.4)
  }
  if (NROW(reg$point)) {
    p <- p + ggplot2::geom_point(
      data = reg$point, ggplot2::aes(x = xmin, y = row),
      inherit.aes = FALSE, shape = 21, size = 2, colour = "black", fill = NA)
  }
  if (nrow(object$changepoints) > 0) {
    p <- p + ggplot2::geom_vline(
      xintercept = x_vals[object$changepoints$cp],
      alpha = cptline_alpha, color = cptline_color,
      linetype = cptline_type, linewidth = cptline_linewidth
    )
  }
  with_alt(p, paste0(cpt_alt_text(object), " Drawn as a heatmap with ",
                     length(vars), " rows, one per coordinate, sharing the ",
                     "changepoint rules."))
}

# Internal: a multivariate result's regions, one row per region and
# coordinate it covers: `band` for stretches and `point` for single
# observations, with the coordinate's row in a heatmap. A result that does
# not say which coordinates a region affects means all of them.
#' @noRd
regions_by_coordinate <- function(object, vars, x_vals) {
  reg <- object$regions
  if (is.null(reg) || !nrow(reg)) return(NULL)
  # The names are stored as one string; looked for whole, since a column
  # may have a comma in its own name.
  covers <- function(text) {
    vars[vapply(vars, function(v) {
      grepl(paste0(", ", v, ", "), paste0(", ", text, ", "), fixed = TRUE)
    }, logical(1))]
  }
  rows <- lapply(seq_len(nrow(reg)), function(i) {
    on <- if ("coordinates" %in% names(reg)) covers(reg$coordinates[i]) else
      vars
    if (!length(on)) on <- vars
    from <- reg$start[i]
    tibble::tibble(
      coordinate = factor(on, levels = vars), xmin = x_vals[from],
      xmax = x_vals[reg$end[i]], row = length(vars) + 1L - match(on, vars),
      value = vapply(on, function(v) as.numeric(object$data_wide[[v]][from]),
                     numeric(1), USE.NAMES = FALSE),
      point = if ("type" %in% names(reg)) reg$type[i] %in% "point" else FALSE)
  })
  out <- do.call(rbind, rows)
  list(band = out[!out$point, , drop = FALSE],
       point = out[out$point, , drop = FALSE])
}

#' ggchangepoint theme
#'
#' A minimal, publication-ready ggplot2 theme for changepoint plots.
#'
#' @param base_size Base font size. Defaults to 11.
#' @param base_family Base font family. Defaults to "".
#'
#' @return A ggplot2 theme object.
#' @export
#'
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_ggcpt()
#' @family accessibility scales
theme_ggcpt <- function(base_size = 11, base_family = "") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", hjust = 0.5),
      axis.title = ggplot2::element_text(face = "bold"),
      strip.text = ggplot2::element_text(face = "bold"),
      # Legends read better beside the panel than under it when the labels
      # are method names, and a slightly larger legend text is the cheapest
      # accessibility win available in a theme.
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.95)),
      plot.title.position = "plot",
      plot.caption = ggplot2::element_text(colour = "grey30")
    )
}

#' Annotate segments with alternating shading
#'
#' Adds alternating shaded rectangles to highlight segments between
#' changepoints.
#'
#' @param cp Changepoint indices (including 0 and n).
#' @param n Length of the series.
#' @param fill Colors for alternating segments. Defaults to c("grey90", "white").
#' @param alpha Alpha for fill. Defaults to 0.5.
#' @param ... Additional arguments passed to \code{annotate}.
#'
#' @return A list of ggplot annotations.
#' @export
#' @family result class
#' @examples
#' library(ggplot2)
#' set.seed(2026)
#' fit <- cpt_detect(c(rnorm(50), rnorm(50, 4)), method = "pelt")
#' ggplot(fit$data, aes(index, value)) +
#'   annotate_segments(fit$changepoints$cp, n = nrow(fit$data)) +
#'   geom_line()
annotate_segments <- function(cp, n, fill = c("grey90", "white"),
                               alpha = 0.5, ...) {
  breaks <- sort(unique(c(0, as.integer(cp), n)))
  annotations <- list()
  for (i in seq_len(length(breaks) - 1)) {
    annotations[[i]] <- ggplot2::annotate(
      "rect",
      xmin = breaks[i], xmax = breaks[i + 1],
      ymin = -Inf, ymax = Inf,
      fill = fill[((i - 1) %% length(fill)) + 1],
      alpha = alpha,
      ...
    )
  }
  annotations
}

# Internal: how many coordinates a result has. 1 for a univariate result
# (including a one-column matrix, which `data_wide` still records), more for
# a genuinely multivariate one.
#' @noRd
n_coordinates <- function(object) {
  if (is.null(object$data_wide)) return(1L)
  length(setdiff(names(object$data_wide), c("index", "index_value")))
}
