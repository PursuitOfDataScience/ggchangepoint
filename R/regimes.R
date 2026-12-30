# ---------------------------------------------------------------------------
# Theme AE (0.8.0): regimes. A segmentation says the series changed; it does
# not say the series came BACK. Markov-switching and hidden Markov models
# answer the neighbouring question, recurring states, and a large applied
# audience reaches for them first. Two bridges: cpt_regimes() labels the
# segments of any segmentation by the regime they belong to, and
# cpt_from_states() turns a decoded state sequence (an HMM's, or any
# labelling) into a ggcpt, so every plot, metric and comparison in the
# package reaches the HMM audience.
# ---------------------------------------------------------------------------

#' Recurring regimes: which segments are the same state, returned to
#'
#' A segmentation treats every segment as new. \code{cpt_regimes()} asks
#' which of them are the same regime: it groups the segments of a fit by
#' their parameters (the level, the variance, or both), choosing the number
#' of regimes by an information criterion, so "these four segments are one
#' state the series keeps returning to" becomes something the result says.
#' For a fit made with \code{\link{cpt_from_states}()}, the regimes are the
#' model's states and nothing is estimated.
#'
#' @param x A \code{ggcpt} result. For the \code{print()}, \code{tidy()},
#'   \code{glance()}, \code{augment()} and \code{autoplot()} methods, a
#'   \code{ggcpt_regimes} object.
#' @param k Number of regimes. Defaults to \code{NULL}: chosen by
#'   \code{criterion} over 1 to \code{k_max}.
#' @param k_max Largest number of regimes considered when \code{k} is
#'   \code{NULL}. Defaults to 10 (and never more than the number of
#'   segments).
#' @param criterion \code{"bic"} (default) or \code{"aic"}: the Gaussian
#'   likelihood of the series with every segment of a regime sharing its
#'   parameters, penalised per regime.
#' @param on What makes two segments the same regime: \code{"mean"} (their
#'   level, one per coordinate for a multivariate fit), \code{"var"} (their
#'   variance about their own means) or \code{"meanvar"} (both). Defaults to
#'   \code{NULL}, which reads it off the fit's \code{change_in} and refuses
#'   a change type with no regime parameter (a slope, a distribution, a
#'   network).
#' @param ... Unused.
#' @param object A \code{ggcpt_regimes} object, for \code{autoplot()}.
#' @param type For \code{autoplot()}: \code{"series"} (default; the series
#'   coloured by regime, with each regime's level) or \code{"criterion"}
#'   (the information criterion against the number of regimes).
#'
#' @section How the regimes are found:
#' The segmentation is held fixed and only the grouping is chosen. For
#' \code{on = "mean"} the cost of a grouping is the residual sum of squares
#' of the series about its regime means, which is the segments' own residual
#' sum of squares plus, for each regime, the length-weighted spread of its
#' segments' means; for \code{"var"} it is \eqn{\sum_r N_r \log
#' \hat\sigma^2_r}, each regime pooling its segments' sums of squares about
#' their own means; \code{"meanvar"} pools both. For a univariate fit with
#' \code{"mean"} or \code{"var"} the best grouping for every number of
#' regimes is found exactly (by dynamic programming over the segments
#' sorted by the parameter, where the optimal groups are contiguous);
#' otherwise by agglomerative merging, each step joining the two regimes
#' whose union costs least. For \code{"mean"} the criterion is \eqn{n d
#' \log(\mathrm{RSS}/(n d)) + \kappa k d} with \eqn{d} coordinates, each
#' first divided by its own noise standard deviation (the pooled one within
#' segments), and \eqn{\kappa = \log n} (BIC) or 2 (AIC); for the others it
#' is the cost above plus \eqn{\kappa} times the number of parameters. Up
#' to 0.8.0 a multivariate fit was scored without the \eqn{d} in the first
#' term and without the scaling, which chose too few regimes.
#'
#' Measured on 2,000 series of 500 observations alternating between two
#' levels over five segments of 100, segmented by \code{"pelt"}: two
#' regimes were chosen in 90\% of series for levels one noise standard
#' deviation apart (94\% of those where the five segments were found), and
#' in 94\% at 1.5 and at 2. Most of the others chose three.
#'
#' @section When the segments are not the right object:
#' A regime that recurs with a structure (states that switch with fixed
#' probabilities, soft assignment of observations, a known number of
#' states) is what a hidden Markov model describes, and it estimates the
#' switching and the segmentation together. Fit one with \pkg{depmixS4},
#' \pkg{HiddenMarkov} or \pkg{momentuHMM} and bring its decoded states in
#' with \code{\link{cpt_from_states}()}. \code{cpt_regimes()} is for the
#' other direction: a segmentation you already trust, and the question of
#' which of its segments are the same.
#'
#' @return A \code{ggcpt_regimes} object, a list with \code{segments} (the
#'   fit's segments with \code{regime}, \code{regime_change}, whether the
#'   regime differs from the previous segment's, and the parameters used),
#'   \code{regimes} (one row per regime: \code{regime}, \code{n_segments},
#'   \code{n_obs}, \code{share} of the observations, \code{mean} and
#'   \code{sd}), \code{criterion} (one row per number of regimes considered:
#'   \code{k}, \code{cost}, \code{criterion} and \code{selected}; \code{NULL}
#'   for regimes taken from a model), \code{transitions} (counts of
#'   regime-to-regime moves between consecutive segments), \code{k},
#'   \code{on}, \code{source} (\code{"estimated"} or \code{"model"}) and the
#'   \code{fit}. \code{print()}, \code{tidy()} (the segments),
#'   \code{glance()}, \code{augment()} (each observation's regime and
#'   regime mean) and \code{autoplot()} work on it.
#' @seealso \code{\link{cpt_from_states}()}; \code{\link{cpt_segment_models}()}
#'   for a model of your own in every segment.
#' @family panels and regimes
#' @export
#' @examples
#' set.seed(2026)
#' # a series that keeps returning to its low level
#' x <- c(rnorm(80), rnorm(60, 3), rnorm(80), rnorm(60, 3), rnorm(80))
#' fit <- cpt_detect(x, method = "pelt")
#' reg <- cpt_regimes(fit)
#' reg
#' ggplot2::autoplot(reg)
cpt_regimes <- function(x, k = NULL, k_max = 10,
                        criterion = c("bic", "aic"), on = NULL, ...) {
  if (!is_ggcpt(x)) {
    cpt_abort("`x` must be a ggcpt result, from cpt_detect(), as_ggcpt() or ",
              "cpt_from_states().", class = "bad_argument")
  }
  criterion <- cpt_match_arg(criterion)
  validate_scalar(k_max, "k_max", min = 1)
  if (!is.null(k)) validate_scalar(k, "k", min = 1)
  segs <- x$segments
  m <- nrow(segs)
  Y <- wide_values(x)
  if (is.null(Y)) Y <- matrix(as.numeric(x$data$value), ncol = 1)
  if (anyNA(Y)) {
    cpt_abort("cpt_regimes() needs a complete series; this fit has missing ",
              "values.", class = "non_finite")
  }
  n <- nrow(Y)

  if ("regime" %in% names(segs)) {
    labels <- as.character(segs$regime)
    on <- on %||% "mean"
    source <- "model"
    crit_tab <- NULL
  } else {
    on <- regimes_on(on, x$change_in)
    source <- "estimated"
    stats_seg <- segment_stats(noise_scaled(Y, segs), segs)
    k_hi <- min(m, as.integer(k %||% k_max))
    if (!is.null(k) && k > m) {
      cpt_abort("`k = ", k, "` regimes cannot be formed from ", m,
                " segment(s).", class = "bad_argument")
    }
    groupings <- regime_groupings(stats_seg, on, k_hi)
    d <- ncol(Y) * (if (on == "meanvar") 2L else 1L)
    kappa <- if (criterion == "bic") log(n) else 2
    crit_tab <- tibble::tibble(
      k = seq_len(k_hi),
      cost = vapply(groupings, function(g) g$cost, numeric(1)),
      criterion = NA_real_,
      selected = FALSE)
    crit_tab$criterion <- crit_tab$cost + kappa * crit_tab$k * d
    pick <- if (!is.null(k)) as.integer(k) else which.min(crit_tab$criterion)
    crit_tab$selected[pick] <- TRUE
    labels <- relabel_by_appearance(groupings[[pick]]$group)
  }

  out <- regime_tables(x, Y, segs, labels, on, source, crit_tab, criterion)
  out$k_given <- !is.null(k)
  out
}

# Internal: every coordinate in units of its own noise, the pooled standard
# deviation within segments. The cost of a grouping adds squares over
# coordinates, so a coordinate measured in thousands decided it alone.
#' @noRd
noise_scaled <- function(Y, segs) {
  if (ncol(Y) == 1L) return(Y)
  ss <- Reduce(`+`, lapply(segment_stats(Y, segs), `[[`, "ss"))
  s <- sqrt(ss / max(nrow(Y) - nrow(segs), 1L))
  s[!is.finite(s) | s <= 0] <- 1
  sweep(Y, 2, s, `/`)
}

# Internal: which parameter defines a regime, from `on` or the fit.
#' @noRd
regimes_on <- function(on, change_in) {
  if (!is.null(on)) return(cpt_match_arg(on, c("mean", "var", "meanvar")))
  ci <- scalar_chr(change_in)
  if (!is.na(ci) && ci %in% c("mean", "var", "meanvar")) return(ci)
  if (!is.na(ci) && grepl("mean", ci, fixed = TRUE)) return("mean")
  cpt_abort("This fit's change type is \"", ci, "\", which has no regime ",
            "parameter cpt_regimes() can group by. Pass `on = \"mean\"`, ",
            "\"var\" or \"meanvar\" to group the segments by that instead.",
            class = "unsupported", data = list(change_in = ci))
}

# Internal: per-segment sufficient statistics: length, mean vector and the
# sum of squares about the segment's own mean (per coordinate).
#' @noRd
segment_stats <- function(Y, segs) {
  lapply(seq_len(nrow(segs)), function(j) {
    W <- Y[segs$start[j]:segs$end[j], , drop = FALSE]
    mu <- colMeans(W)
    list(n = nrow(W), mean = mu, ss = colSums(sweep(W, 2, mu)^2))
  })
}

# Internal: the cost of one regime made of segments `idx`.
#   mean:    sum of squares about the pooled mean (all coordinates)
#   var:     N log(pooled within-segment variance), summed over coordinates
#   meanvar: N log(pooled variance about the pooled mean)
#' @noRd
regime_cost <- function(st, idx, on) {
  N <- sum(vapply(st[idx], function(s) s$n, numeric(1)))
  M <- Reduce(`+`, lapply(st[idx], function(s) s$n * s$mean)) / N
  ss_within <- Reduce(`+`, lapply(st[idx], function(s) s$ss))
  between <- Reduce(`+`, lapply(st[idx], function(s) s$n * (s$mean - M)^2))
  switch(on,
    mean = sum(ss_within + between),
    var = sum(N * log(pmax(ss_within / N, .Machine$double.eps))),
    meanvar = sum(N * log(pmax((ss_within + between) / N,
                               .Machine$double.eps))))
}

# Internal: the best grouping of the segments into k = 1..k_hi regimes:
# exact by dynamic programming for a one-dimensional parameter (the
# segments sorted by it, the groups contiguous in that order), greedy
# agglomeration otherwise. Returns, per k, the group of every segment and
# the total cost, on the scale the criterion uses: n d log(RSS / (n d)) for
# "mean", the summed N log(variance) for the others. The d belongs there:
# minus twice the log-likelihood of n observations of d coordinates sums over
# n d residuals. With n log(RSS / n) the fit counted once while the penalty
# counted d times, and two clear regimes became one from 5 coordinates on.
#' @noRd
regime_groupings <- function(st, on, k_hi) {
  m <- length(st)
  n <- sum(vapply(st, function(s) s$n, numeric(1)))
  d <- length(st[[1]]$mean)
  to_scale <- function(c) {
    if (on != "mean") return(c)
    n * d * log(max(c, .Machine$double.eps) / (n * d))
  }
  if (d == 1L && on %in% c("mean", "var")) {
    key <- vapply(st, function(s) {
      if (on == "mean") s$mean else s$ss / s$n
    }, numeric(1))
    o <- order(key)
    seg_cost <- matrix(Inf, m, m)
    for (i in seq_len(m)) for (j in i:m) {
      seg_cost[i, j] <- regime_cost(st, o[i:j], on)
    }
    # D[k, j]: best cost of the first j sorted segments in k groups.
    D <- matrix(Inf, k_hi, m)
    B <- matrix(0L, k_hi, m)
    D[1, ] <- seg_cost[1, ]
    if (k_hi >= 2L) for (kk in 2:k_hi) for (j in kk:m) {
      cand <- D[kk - 1L, (kk - 1L):(j - 1L)] + seg_cost[kk:j, j]
      w <- which.min(cand)
      D[kk, j] <- cand[w]
      B[kk, j] <- (kk - 2L) + w
    }
    lapply(seq_len(k_hi), function(kk) {
      group <- integer(m)
      j <- m
      for (g in kk:1) {
        i <- if (g == 1L) 1L else B[g, j] + 1L
        group[o[i:j]] <- g
        j <- i - 1L
      }
      list(group = group, cost = to_scale(D[kk, m]))
    })
  } else {
    groups <- as.list(seq_len(m))
    out <- vector("list", m)
    cost_of <- function(gs) sum(vapply(gs, function(g) regime_cost(st, g, on),
                                       numeric(1)))
    label <- function(gs) {
      lab <- integer(m)
      for (g in seq_along(gs)) lab[gs[[g]]] <- g
      lab
    }
    out[[m]] <- list(group = label(groups), cost = to_scale(cost_of(groups)))
    while (length(groups) > 1L) {
      best <- NULL
      best_delta <- Inf
      base <- vapply(groups, function(g) regime_cost(st, g, on), numeric(1))
      for (a in seq_len(length(groups) - 1L)) {
        for (b in (a + 1L):length(groups)) {
          delta <- regime_cost(st, c(groups[[a]], groups[[b]]), on) -
            base[a] - base[b]
          if (delta < best_delta) {
            best_delta <- delta
            best <- c(a, b)
          }
        }
      }
      groups[[best[1]]] <- c(groups[[best[1]]], groups[[best[2]]])
      groups[[best[2]]] <- NULL
      out[[length(groups)]] <- list(group = label(groups),
                                    cost = to_scale(cost_of(groups)))
    }
    out[seq_len(k_hi)]
  }
}

# Internal: regime labels in order of first appearance: the first segment
# is in regime 1, the next new regime is 2, and so on.
#' @noRd
relabel_by_appearance <- function(group) {
  as.character(match(group, unique(group)))
}

# Internal: assemble the ggcpt_regimes object.
#' @noRd
regime_tables <- function(x, Y, segs, labels, on, source, crit_tab,
                          criterion) {
  st <- segment_stats(Y, segs)
  lv <- unique(labels)
  seg_tab <- tibble::tibble(seg_id = segs$seg_id, start = segs$start,
                            end = segs$end, n = segs$n, regime = labels,
                            regime_change = c(TRUE, labels[-1] !=
                                                labels[-length(labels)]))
  if (ncol(Y) == 1L) {
    seg_tab$mean <- vapply(st, function(s) s$mean, numeric(1))
    seg_tab$sd <- vapply(st, function(s) sqrt(s$ss / max(s$n - 1, 1)),
                         numeric(1))
  }
  reg_tab <- tibble::tibble(
    regime = lv,
    n_segments = vapply(lv, function(r) sum(labels == r), integer(1),
                        USE.NAMES = FALSE),
    n_obs = vapply(lv, function(r) sum(segs$n[labels == r]), numeric(1),
                   USE.NAMES = FALSE),
    share = NA_real_)
  reg_tab$share <- reg_tab$n_obs / sum(segs$n)
  if (ncol(Y) == 1L) {
    rows <- lapply(lv, function(r) {
      v <- unlist(lapply(which(labels == r), function(j) {
        Y[segs$start[j]:segs$end[j], 1]
      }))
      c(mean(v), stats::sd(v))
    })
    reg_tab$mean <- vapply(rows, `[`, numeric(1), 1)
    reg_tab$sd <- vapply(rows, `[`, numeric(1), 2)
  }
  trans <- matrix(0L, length(lv), length(lv), dimnames = list(from = lv,
                                                               to = lv))
  if (length(labels) > 1L) {
    for (j in 2:length(labels)) {
      if (labels[j] != labels[j - 1L]) {
        trans[labels[j - 1L], labels[j]] <- trans[labels[j - 1L],
                                                  labels[j]] + 1L
      }
    }
  }
  structure(list(segments = seg_tab, regimes = reg_tab,
                 criterion = crit_tab, transitions = trans,
                 k = length(lv), on = on, source = source,
                 criterion_name = if (is.null(crit_tab)) NA_character_ else
                   criterion,
                 fit = x),
            class = "ggcpt_regimes")
}

#' @rdname cpt_regimes
#' @export
print.ggcpt_regimes <- function(x, ...) {
  segs <- x$segments
  cat("ggcpt_regimes (", x$k, " regime", if (x$k != 1) "s", " over ",
      nrow(segs), " segment", if (nrow(segs) != 1) "s", ")\n", sep = "")
  cat_field("Source", if (x$source == "model") {
    "the model's states (cpt_from_states())"
  } else {
    paste0("estimated from the segments' ", x$on,
           if (isTRUE(x$k_given)) {
             paste0(", with k = ", x$k, " as asked for")
           } else {
             paste0(", their number chosen by ", toupper(x$criterion_name))
           })
  })
  recur <- x$regimes$regime[x$regimes$n_segments > 1L]
  cat_field("Recurring", if (length(recur)) {
    paste0("regime ", paste(recur, collapse = ", "))
  } else {
    "none (every regime is one segment)"
  })
  same <- segs$end[-nrow(segs)][!segs$regime_change[-1]]
  if (length(same)) {
    cat_field("Same regime across",
              paste0(length(same), " changepoint(s), at ",
                     paste(utils::head(same, 5), collapse = ", "),
                     if (length(same) > 5) ", ..." else ""))
  }
  cat("\n")
  print(tibble::as_tibble(x$regimes), n = 10)
  invisible(x)
}

#' @rdname cpt_regimes
#' @export
tidy.ggcpt_regimes <- function(x, ...) {
  tibble::as_tibble(x$segments)
}

#' @rdname cpt_regimes
#' @export
glance.ggcpt_regimes <- function(x, ...) {
  sel <- if (is.null(x$criterion)) NULL else
    x$criterion[x$criterion$selected, , drop = FALSE]
  tibble::tibble(
    k = x$k,
    n_segments = nrow(x$segments),
    n_recurring = sum(x$regimes$n_segments > 1L),
    on = x$on,
    source = x$source,
    criterion = x$criterion_name,
    value = if (is.null(sel) || !nrow(sel)) NA_real_ else sel$criterion
  )
}

#' @rdname cpt_regimes
#' @export
augment.ggcpt_regimes <- function(x, ...) {
  fit <- x$fit
  segs <- x$segments
  n <- nrow(fit$data)
  reg <- rep(segs$regime, segs$n)
  out <- tibble::tibble(index = plot_index(fit), value = fit$data$value,
                        .regime = reg)
  if ("mean" %in% names(x$regimes)) {
    out$.regime_mean <- x$regimes$mean[match(reg, x$regimes$regime)]
  }
  out[seq_len(n), , drop = FALSE]
}

#' @rdname cpt_regimes
#' @export
autoplot.ggcpt_regimes <- function(object, type = c("series", "criterion"),
                                   ...) {
  type <- cpt_match_arg(type)
  if (type == "criterion") {
    if (is.null(object$criterion)) {
      cpt_abort("These regimes are the model's states, so no number of ",
                "regimes was chosen and there is no criterion to draw.",
                class = "capability_absent")
    }
    d <- object$criterion
    return(ggplot2::ggplot(d, ggplot2::aes(x = k, y = criterion)) +
             ggplot2::geom_line(colour = "grey40") +
             ggplot2::geom_point(ggplot2::aes(colour = selected), size = 2.5) +
             ggplot2::scale_colour_manual(values = c(`TRUE` = "#D55E00",
                                                     `FALSE` = "grey40"),
                                          guide = "none") +
             ggplot2::scale_x_continuous(breaks = d$k) +
             ggplot2::labs(x = "Number of regimes",
                           y = toupper(object$criterion_name),
                           title = "Choosing the number of regimes") +
             theme_ggcpt())
  }
  fit <- object$fit
  segs <- object$segments
  d <- tibble::tibble(index = plot_index(fit),
                      value = as.numeric(fit$data$value),
                      regime = factor(rep(segs$regime, segs$n),
                                      levels = object$regimes$regime))
  d$run <- rep(seq_len(nrow(segs)), segs$n)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = index, y = value)) +
    ggplot2::geom_line(colour = "grey75") +
    ggplot2::geom_point(ggplot2::aes(colour = regime), size = 0.9)
  if ("mean" %in% names(object$regimes)) {
    lv <- tibble::tibble(
      start = plot_index(fit)[segs$start], end = plot_index(fit)[segs$end],
      level = object$regimes$mean[match(segs$regime,
                                         object$regimes$regime)],
      regime = factor(segs$regime, levels = object$regimes$regime))
    p <- p + ggplot2::geom_segment(
      data = lv, ggplot2::aes(x = start, xend = end, y = level, yend = level,
                              colour = regime),
      linewidth = 1.1, inherit.aes = FALSE)
  }
  p + scale_colour_cpt(name = "Regime") +
    ggplot2::labs(x = plot_index_label(fit), y = "Value",
                  title = paste0(object$k, " regime", if (object$k != 1) "s",
                                 " over ", nrow(segs), " segments"),
                  subtitle = if (object$source == "model") {
                    "Regimes: the model's states"
                  } else {
                    paste0("Segments grouped by ", object$on, " (",
                           toupper(object$criterion_name), ")")
                  }) +
    theme_ggcpt()
}

#' Turn a state sequence into a changepoint result
#'
#' Hidden Markov and Markov-switching models describe a series by a state
#' at every time point, and the moments the state changes are changepoints.
#' \code{cpt_from_states()} turns a decoded state sequence into a
#' \code{ggcpt} result whose segments carry their state as a \code{regime}
#' column, so every plot, metric and comparison in this package applies to
#' the model: score it against labelled changes with
#' \code{\link{cpt_metrics}()}, set it beside a detector with
#' \code{\link{ggcpt_compare}()}, and read its regimes with
#' \code{\link{cpt_regimes}()}.
#'
#' @param states The state at every time point: an integer, factor or
#'   character vector (the decoded path of any hidden Markov or
#'   Markov-switching model, or a labelling of your own), or a model fitted
#'   with \pkg{depmixS4} (class \code{depmix.fitted}), whose Viterbi path is
#'   used.
#' @param x The series. May be omitted for a \pkg{depmixS4} model, whose
#'   response is used (a matrix when the model has several).
#' @param method Method label for the result. Defaults to \code{"hmm"}.
#' @param change_in What the states differ in. Defaults to \code{"mean"}.
#' @param index Optional time index, one value per observation.
#'
#' @return A \code{ggcpt} object with a changepoint at every state
#'   transition (the last time point before the state changes, this
#'   package's convention), a \code{regime} column on its segments, the
#'   model as \code{$fit} when one was given, and, for a \pkg{depmixS4}
#'   model, \code{regime_prob} on the segments: the mean posterior (smoothed)
#'   probability of the segment's state over its observations.
#' @seealso \code{\link{cpt_regimes}()}, \code{\link{as_ggcpt}()}.
#' @family panels and regimes
#' @export
#' @examples
#' set.seed(2026)
#' states <- rep(c(1, 2, 1, 2), times = c(60, 40, 50, 50))
#' x <- rnorm(200, mean = c(0, 3)[states])
#' fit <- cpt_from_states(states, x)
#' fit
#' cpt_regimes(fit)
#' @examplesIf requireNamespace("depmixS4", quietly = TRUE)
#' mod <- depmixS4::depmix(x ~ 1, data = data.frame(x = x), nstates = 2)
#' hmm <- depmixS4::fit(mod, verbose = FALSE)
#' cpt_from_states(hmm)$changepoints
cpt_from_states <- function(states, x = NULL, method = "hmm",
                            change_in = "mean", index = NULL) {
  model <- NULL
  prob <- NULL
  if (inherits(states, "depmix.fitted")) {
    need_pkg("depmixS4")
    model <- states
    if (length(model@ntimes) != 1L) {
      cpt_abort("This depmixS4 model was fitted to ", length(model@ntimes),
                " series at once; cpt_from_states() takes one. Decode each ",
                "series' states and pass them one at a time.",
                class = "bad_argument")
    }
    post <- depmixS4::posterior(model, type = "viterbi")
    states <- post$state
    sm <- tryCatch(depmixS4::posterior(model, type = "smoothing"),
                   error = function(e) NULL)
    if (is.matrix(sm) && nrow(sm) == length(states)) prob <- sm
    if (is.null(x)) {
      ys <- lapply(model@response[[1]], function(r) as.numeric(r@y))
      x <- if (length(ys) == 1L) ys[[1]] else do.call(cbind, ys)
    }
  }
  if (is.null(x)) {
    cpt_abort("`x`, the series the states belong to, is needed unless ",
              "`states` is a fitted depmixS4 model.", class = "bad_argument")
  }
  if (!(is.atomic(states) || is.factor(states)) || is.null(states)) {
    cpt_abort("`states` must be a vector of states, one per time point, or a ",
              "fitted depmixS4 model.", class = "bad_type")
  }
  if (anyNA(states)) {
    cpt_abort("`states` has ", sum(is.na(states)), " missing value(s); every ",
              "time point needs a state.", class = "non_finite")
  }
  n <- if (is.matrix(x) || is.data.frame(x)) nrow(x) else length(x)
  if (length(states) != n) {
    cpt_abort("`states` has ", length(states), " values and the series ", n,
              "; they must match, one state per time point.",
              class = "bad_argument")
  }
  lab <- as.character(states)
  cp <- which(lab[-1] != lab[-n])
  fit <- as_ggcpt(cp, x, method = method, change_in = change_in,
                  index = index, fit = model)
  seg <- fit$segments
  fit$segments$regime <- lab[seg$start]
  if (!is.null(prob)) {
    code <- match(as.numeric(states), seq_len(ncol(prob)))
    fit$segments$regime_prob <- vapply(seq_len(nrow(seg)), function(j) {
      rows <- seg$start[j]:seg$end[j]
      mean(prob[cbind(rows, code[rows])])
    }, numeric(1))
  }
  fit
}
