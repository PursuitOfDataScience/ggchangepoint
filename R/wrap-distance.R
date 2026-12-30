# ---------------------------------------------------------------------------
# Changes in anything that has a distance. A text, a network or
# an image has no mean to change, but two of them can be compared, and a
# change of regime shows as blocks in the matrix of distances: small within a
# regime, large between regimes. The cost of a segment is half the average
# distance within it times its length, which for squared Euclidean distances
# is the within-segment sum of squares, so this is optimal partitioning with
# "sum of squares" read for any distance (Harchaoui and Cappe 2007; Arlot,
# Celisse and Harchaoui 2019).
#
# Implemented here, not wrapped. The graph-based two-sample tests that have a
# package (gSeg) found a shift of 0.3 standard deviations in ten dimensions
# in 40 to 44% of series at a 5% level, and this cost in 75%.
# ---------------------------------------------------------------------------

#' Kernel wrapper: changes in anything that has a distance
#'
#' Segments a sequence of objects from the distances between them: texts,
#' networks, images, curves, mixed records. Pass \code{\link{cpt_detect}()} a
#' \code{\link[stats]{dist}} object, with any distance you can defend. Given
#' a numeric vector or matrix it works on Euclidean distances, and is then a
#' nonparametric method for changes of any kind in the distribution.
#'
#' @param x A \code{dist} object with one entry per pair of time points, in
#'   time order; or a numeric vector, or a matrix or data frame with one row
#'   per time point.
#' @param kernel \code{"energy"} (default) uses the distances themselves,
#'   raised to \code{power}: the cost of the energy statistic behind
#'   \code{\link{ecp_wrapper}()}. \code{"gaussian"} uses \eqn{2 - 2
#'   \exp(-d^2 / (2 h^2))}, which stops counting how far apart two objects
#'   are once they are far apart, so outliers weigh less.
#' @param power Exponent on the distances for \code{"energy"}, above 0 and
#'   at most 2. Defaults to \code{1}. With \code{2} and Euclidean distances
#'   only changes in the mean count.
#' @param bandwidth The \eqn{h} of \code{"gaussian"}. Defaults to
#'   \code{NULL}, the median distance.
#' @param penalty Penalty per changepoint, in units of the distance.
#'   Defaults to \code{NULL}: calibrated by permutation (see the section).
#' @param alpha Level of the calibrated penalty: how often a sequence
#'   without a change may be given one. Defaults to \code{0.05}.
#' @param B Permutations. Defaults to \code{99}.
#' @param min_seg_len Shortest segment. Defaults to \code{5}.
#' @param standardise For a numeric \code{x}, divide each coordinate by its
#'   noise standard deviation (estimated from first differences) before
#'   computing distances, so that no coordinate dominates because of its
#'   units? Defaults to \code{TRUE}.
#' @param seed Optional seed for the permutations, scoped to the call.
#'
#' @section The penalty:
#' If nothing changes, the objects could have come in any order. The
#' smallest penalty at which the search reports no change is therefore
#' computed for \code{B} random orders, and the penalty used is the value
#' that \code{alpha} of them exceed. A sequence of exchangeable objects is
#' then given a change with probability at most \code{alpha}, for any
#' distance and any distribution. The fit's \code{p_value} says where the
#' observed order falls among the random ones. Autocorrelated objects are
#' not exchangeable, and will be given too many changes: 37\% of series of
#' 200 without a change got one at a lag-one correlation of 0.3, and all of
#' them at 0.7.
#'
#' @section What it finds:
#' Two changes, after 50 and 100 of 150 objects, 200 sequences each, share
#' with exactly those two reported within 3 positions: strings of 40 letters
#' whose letter frequencies change (distance between the counts) 100\%,
#' networks of 20 nodes with communities that appear and vanish 90\%,
#' ten-dimensional normal vectors shifted by 0.6 standard deviations in every
#' coordinate 84\%. A change in spread alone is harder: a standard deviation
#' that doubles half way through 200 numbers was located within 10 positions
#' in 42\% of series, in 74\% with \code{kernel = "gaussian"}, and in 91\% by
#' \code{"pelt"} with \code{change_in = "var"}.
#'
#' Memory and time grow with the square of the length: about 4 seconds for
#' 500 objects, 20 for 1,000 and 90 for 2,000 with the default 99
#' permutations, and under a second with a \code{penalty} of your own.
#' More than 5,000 are refused.
#'
#' @return A \code{ggcpt} object. The changepoints carry \code{strength},
#'   how much of the cost each one saves. \code{$fit$p_value} is the
#'   permutation p-value of \dQuote{nothing changes}. For a \code{dist} input,
#'   \code{$data$value} is the first principal coordinate of the distances,
#'   so that the series can be drawn, and the distances are kept in
#'   \code{$fit$distance} for \code{autoplot(type = "distance")}.
#' @references
#' \insertRef{arlot2019kernel}{ggchangepoint}
#'
#' \insertRef{garreau2018kernel}{ggchangepoint}
#' @export
#' @family changepoint engines
#' @examples
#' set.seed(2026)
#' # Words whose letters change: no mean, but a distance between the counts.
#' word <- function(p) sample(letters[1:4], 30, replace = TRUE, prob = p)
#' words <- c(replicate(30, word(c(1, 1, 1, 1)), simplify = FALSE),
#'            replicate(30, word(c(6, 2, 1, 1)), simplify = FALSE))
#' counts <- t(sapply(words, function(w) table(factor(w, letters[1:4]))))
#' fit <- cpt_detect(dist(counts, "manhattan"), method = "kernel", seed = 1)
#' fit$changepoints
#' ggplot2::autoplot(fit, type = "distance")
kernel_wrapper <- function(x, kernel = c("energy", "gaussian"), power = 1,
                           bandwidth = NULL, penalty = NULL, alpha = 0.05,
                           B = 99, min_seg_len = 5, standardise = TRUE,
                           seed = NULL) {
  kernel <- cpt_match_arg(kernel)
  validate_scalar(power, "power", min = 0, max = 2, min_open = TRUE)
  if (!is.null(bandwidth)) {
    validate_scalar(bandwidth, "bandwidth", min = 0, min_open = TRUE)
  }
  validate_scalar(alpha, "alpha", min = 0, max = 1, min_open = TRUE,
                  max_open = TRUE)
  validate_scalar(B, "B", min = 1)
  validate_scalar(min_seg_len, "min_seg_len", min = 1)
  validate_flag(standardise, "standardise")
  B <- as.integer(B)
  rank_needed <- ceiling((1 - alpha) * (B + 1) - 1e-8)
  if (inherits(penalty, "ggcpt_calibration")) {
    penalty <- resolve_penalty_model(penalty, x, "kernel")
  }
  if (is.null(penalty) && rank_needed > B) {
    cpt_abort("`B = ", B, "` permutations cannot calibrate a level of ",
              format(alpha), ": at least ", ceiling(1 / alpha - 1e-8) - 1L,
              " are needed.", class = "bad_argument")
  }

  is_dist <- inherits(x, "dist")
  if (is_dist) {
    n <- attr(x, "Size")
    check_kernel_length(n)
    if (anyNA(x) || any(!is.finite(x)) || any(x < 0)) {
      cpt_abort("A distance must be a finite number of zero or more, for ",
                "every pair.", class = "non_finite")
    }
    D <- as.matrix(x)
    dimnames(D) <- NULL
    data_vec <- principal_coordinate(D)
    X <- NULL
  } else {
    validate_data(x)
    X <- if (is.matrix(x) || is.data.frame(x)) as_mv_matrix(x) else
      matrix(as_uni_vector(x, "kernel"), ncol = 1L)
    n <- nrow(X)
    check_kernel_length(n)
    data_vec <- as.numeric(X[, 1])
  }
  if (n < 2 * min_seg_len) {
    cpt_abort("`kernel` needs at least twice `min_seg_len` observations (",
              n, " given).", class = "short_series", data = list(n = n))
  }
  raw <- if (is_dist) D else NULL
  as_kernel <- function(D) {
    if (kernel == "energy") return(if (power != 1) D^power else D)
    h <- bandwidth %||% stats::median(D[upper.tri(D)])
    if (!is.finite(h) || h <= 0) h <- max(D)
    if (h > 0) 2 - 2 * exp(-D^2 / (2 * h^2)) else D
  }
  # The matrix of an order of the observations. The coordinates' noise
  # scales come from first differences, which depend on the order, so they
  # are estimated again for every random one: a coordinate that happens to
  # drift has small differences and is weighted up in the order observed.
  # With its scales kept for all orders, ten standard normal coordinates
  # were given a change in 7.7% of series at a level of 5%.
  standardised <- function(o) {
    Z <- X[o, , drop = FALSE]
    as_kernel(as.matrix(stats::dist(sweep(Z, 2L, coordinate_scales(Z), "/"))))
  }
  D <- if (is_dist) as_kernel(D) else if (standardise) {
    standardised(seq_len(n))
  } else {
    as_kernel(as.matrix(stats::dist(X)))
  }
  dimnames(D) <- NULL
  in_order <- if (is_dist || !standardise || ncol(X) == 1L) {
    function(o) D[o, o]
  } else {
    # Only the coordinates' weights relative to each other are at stake, so
    # each matrix is brought to the same total; one coordinate needs none
    # of this.
    function(o) {
      P <- standardised(o)
      P * (sum(D) / sum(P))
    }
  }

  local_seed(seed)
  p_value <- NA_real_
  pen_type <- "Manual"
  if (is.null(penalty)) {
    pen_type <- "permutation"
    if (max(D) > 0) {
      cal <- permutation_penalty(D, B, rank_needed, min_seg_len, in_order)
      penalty <- cal$penalty
      p_value <- cal$p_value
    } else {
      penalty <- 0
    }
  }
  validate_scalar(penalty, "penalty", min = 0)
  # The penalty is itself a value at which one order goes quiet, up to
  # rounding.
  cp <- kernel_segment(D, penalty * (1 + 1e-9), min_seg_len)$cp

  bounds <- c(0L, cp, n)
  strength <- vapply(seq_along(cp), function(i) {
    a <- bounds[i]
    k <- cp[i]
    b <- bounds[i + 2L]
    kernel_cost(D, a, b) - kernel_cost(D, a, k) - kernel_cost(D, k, b)
  }, numeric(1))
  res <- ggcpt_build(
    data_vec, cp, method = "kernel", change_in = "distribution",
    penalty = c(list(type = pen_type, value = penalty),
                if (pen_type == "permutation") list(target = alpha)),
    fit = list(kernel = kernel, power = power, p_value = p_value,
               distance = raw),
    call = match.call(),
    extra_cp_cols = if (length(cp)) list(strength = strength),
    data_wide = if (NCOL(X) > 1L) mv_data_wide(X))
  res$from_dist <- is_dist
  res
}

# Internal: the distances a fit was found from, as cpt_detect() takes them.
# `$fit$distance` is a plain matrix, and handed over as one it was read as a
# series with a coordinate per column.
#' @noRd
stored_distances <- function(object) {
  D <- object$fit$distance
  if (is.null(D)) {
    cpt_abort("This result was found from the distances between ",
              "observations, and they are not stored on it (it was made ",
              "with `keep_fit = FALSE`, or read back from a file). Run ",
              "cpt_detect() on them again.", class = "capability_absent",
              data = list(method = scalar_chr(object$method)))
  }
  stats::as.dist(D)
}

# Internal: the matrix of distances is held in memory, twice.
#' @noRd
check_kernel_length <- function(n) {
  if (n < 3L) {
    cpt_abort("`kernel` needs at least 3 observations; got ", n, ".",
              class = "short_series", data = list(n = n))
  }
  if (n > 5000L) {
    cpt_abort("`kernel` compares every pair of observations, and ",
              format(n, big.mark = ","), " of them make ",
              format(round(8 * n^2 / 1e9, 1)), " GB of distances. It takes ",
              "at most 5,000: average blocks of neighbours first, or use ",
              "`np` or `ecp`.", class = "unsupported", data = list(n = n))
  }
  invisible(TRUE)
}

# Internal: each coordinate's noise standard deviation, or the plain one
# where first differences are mostly zero, or 1 for a flat coordinate.
#' @noRd
coordinate_scales <- function(X) {
  vapply(seq_len(ncol(X)), function(j) {
    s <- noise_sd(X[, j])
    if (!is.finite(s) || s <= 0) s <- stats::sd(X[, j])
    if (!is.finite(s) || s <= 0) 1 else s
  }, numeric(1))
}

# Internal: cost of the segment a + 1 .. b.
#' @noRd
kernel_cost <- function(D, a, b) {
  i <- seq.int(a + 1L, b)
  sum(D[i, i]) / (2 * (b - a))
}

# Internal: optimal partitioning of a matrix of distances with a zero
# diagonal. `within[a + 1]` is the sum over the block a + 1 .. t, which a new
# object extends by its distances to the ones in it.
#' @noRd
kernel_segment <- function(D, penalty, min_len, locate = TRUE) {
  n <- nrow(D)
  best <- c(-penalty, rep(Inf, n))
  changes <- numeric(n + 1L)
  last <- integer(n)
  within <- numeric(n)
  for (t in seq.int(2L, n)) {
    cs <- c(0, cumsum(D[seq_len(t - 1L), t]))
    a <- seq_len(t)
    within[a] <- within[a] + 2 * (cs[t] - cs)
    if (t < min_len) next
    a <- seq_len(t - min_len + 1L)
    v <- best[a] + within[a] / (2 * (t + 1L - a))
    j <- which.min(v)
    best[t + 1L] <- v[j] + penalty
    changes[t + 1L] <- changes[j] + (j > 1L)
    last[t] <- j - 1L
  }
  k <- changes[n + 1L]
  cp <- integer(0)
  t <- n
  while (locate && last[t] > 0L) {
    t <- last[t]
    cp <- c(t, cp)
  }
  list(cp = cp, changes = k, cost = best[n + 1L] - k * penalty)
}

# Internal: the penalty at which a random order of the objects goes quiet, and
# where the observed order stands among them.
#
# An order's own quiet penalty is the largest saving per changepoint over
# every number of changepoints. It is at least the saving of the best single
# split (typically 15% more), and is climbed to from there: search at the
# penalty reached, and if changepoints come back their average saving is the
# next one to try. Only the largest few of the `B` values decide the
# `rank`-th, so an order found quiet at the level the others have already
# reached is done with after one search.
#' @noRd
permutation_penalty <- function(D, B, rank, min_len,
                                in_order = function(o) D[o, o]) {
  n <- nrow(D)
  above <- upper.tri(D) + 0
  slack <- 1 + 1e-9
  one_split <- function(P) {
    total <- sum(P)
    head <- 2 * cumsum(colSums(P * above))
    rest <- total - 2 * cumsum(colSums(P)) + head
    k <- seq.int(min_len, n - min_len)
    max(0, total / (2 * n) - head[k] / (2 * k) - rest[k] / (2 * (n - k)))
  }
  # The average saving of the changepoints found at `penalty`, or NA when
  # there are none that save more than it.
  climb <- function(P, penalty) {
    s <- kernel_segment(P, penalty * slack, min_len, locate = FALSE)
    if (s$changes == 0) return(NA_real_)
    better <- (sum(P) / (2 * n) - s$cost) / s$changes
    if (better > penalty * slack) better else NA_real_
  }
  observed <- one_split(D)
  while (!is.na(up <- climb(D, observed))) observed <- up

  floor_at <- numeric(B)
  as_extreme <- logical(B)
  for (b in seq_len(B)) {
    P <- in_order(sample.int(n))
    floor_at[b] <- one_split(P)
    level <- function() {
      if (b < B - rank + 1L) 0 else
        sort(floor_at[seq_len(b)], decreasing = TRUE)[B - rank + 1L]
    }
    repeat {
      at <- max(floor_at[b], level())
      up <- climb(P, at)
      if (is.na(up)) break
      floor_at[b] <- up
    }
    # Settled between its floor and `at`; search again only if the observed
    # value lies between them.
    as_extreme[b] <- floor_at[b] >= observed / slack ||
      (at > observed && !is.na(climb(P, observed)))
  }
  list(penalty = sort(floor_at, decreasing = TRUE)[B - rank + 1L],
       p_value = (1 + sum(as_extreme)) / (B + 1))
}

# Internal: the first principal coordinate of a matrix of distances (Gower
# 1966), the best single number per object to draw. By power iteration, from
# a fixed start, with its sign fixed: a full eigendecomposition is cubic.
#' @noRd
principal_coordinate <- function(D) {
  # Centring before and after is the double centring of the matrix.
  A <- -D^2 / 2
  times <- function(v) {
    out <- drop(A %*% (v - mean(v)))
    out - mean(out)
  }
  n <- nrow(D)
  v <- seq_len(n) - (n + 1) / 2 + D[, 1L]
  for (i in seq_len(300L)) {
    w <- times(v)
    size <- sqrt(sum(w^2))
    if (!is.finite(size) || size <= 0) return(numeric(n))
    w <- w / size
    done <- sum(abs(w) * abs(v)) > 1 - 1e-12 && i > 1L
    v <- w
    if (done) break
  }
  lambda <- sum(v * times(v))
  if (lambda <= 0) return(numeric(n))
  v <- v * sqrt(lambda)
  if (v[which.max(abs(v))] < 0) -v else v
}

# Internal: autoplot(type = "distance"). The matrix of distances between
# observations, darker further apart, with the segments outlined on the
# diagonal. A long series is drawn as the averages of `cells` x `cells`
# blocks.
#' @noRd
autoplot_distance <- function(object, index = NULL, cells = 200, ...) {
  extra <- list(...)
  if (length(extra)) {
    cpt_warn("Ignoring unknown argument(s): ",
             paste(names(extra), collapse = ", "), class = "argument_ignored")
  }
  validate_scalar(cells, "cells", min = 2)
  D <- object$fit$distance
  if (is.null(D)) {
    if (isTRUE(object$from_dist)) {
      cpt_abort("The distances are not stored on this result (it was made ",
                "with `keep_fit = FALSE`, or read back from a file).",
                class = "capability_absent",
                data = list(method = scalar_chr(object$method)))
    }
    X <- as.matrix(wide_values(object) %||% object$data$value)
    check_kernel_length(nrow(X))
    D <- as.matrix(stats::dist(sweep(X, 2L, coordinate_scales(X), "/")))
  }
  n <- nrow(D)
  m <- min(n, as.integer(cells))
  bin <- ceiling(seq_len(n) * m / n)
  present <- !is.na(D)
  D[!present] <- 0
  blocks <- function(A) t(rowsum(t(rowsum(A + 0, bin)), bin))
  shown <- blocks(D) / blocks(present)
  hi <- cumsum(tabulate(bin, m)) + 0.5
  lo <- c(0.5, hi[-m])
  tiles <- tibble::tibble(xmin = rep(lo, each = m), xmax = rep(hi, each = m),
                          ymin = rep(lo, m), ymax = rep(hi, m),
                          distance = as.vector(shown))
  outline <- tibble::tibble(lo = object$segments$start - 0.5,
                            hi = object$segments$end + 0.5)
  at <- plot_index(object, index)
  labels <- if (is.null(at) || is.numeric(at) && all(at == seq_len(n))) {
    ggplot2::waiver()
  } else {
    function(b) {
      out <- as.character(at[pmin(pmax(round(b), 1), n)])
      out[is.na(b)] <- NA
      out
    }
  }
  lab <- plot_index_label(object, index)
  p <- ggplot2::ggplot(tiles) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin,
                                    ymax = ymax, fill = distance)) +
    ggplot2::geom_rect(data = outline,
                       ggplot2::aes(xmin = lo, xmax = hi, ymin = lo,
                                    ymax = hi),
                       fill = NA, colour = "black", linewidth = 0.7) +
    ggplot2::scale_fill_gradient(low = "#f7f5fb", high = "#54278f",
                                 name = "Distance", na.value = "grey85") +
    ggplot2::scale_x_continuous(labels = labels, expand = c(0, 0)) +
    ggplot2::scale_y_reverse(labels = labels, expand = c(0, 0)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = lab, y = lab,
                  title = paste0("Distances between observations (",
                                 object$method, ")")) +
    theme_ggcpt() +
    ggplot2::theme(panel.grid = ggplot2::element_blank())
  k <- nrow(object$changepoints)
  with_alt(p, paste0(
    "Matrix of the distances between ", n, " observations in time order, ",
    "darker further apart",
    if (m < n) paste0(", averaged over ", m, " by ", m, " blocks"),
    ". ", k + 1L, " segment", if (k) "s", " outlined on the diagonal",
    if (k) paste0(", changing after ",
                  paste(object$changepoints$cp, collapse = ", ")), "."))
}
