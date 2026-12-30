# ---------------------------------------------------------------------------
# 0.8.0 engines. Two searches the package did not have.
#
# gfpop (Runge, Hocking, Romano, Afghah, Fearnhead and Rigaill 2023) was a
# "planned" row since 0.4.0, waiting on CRAN; it is back. It is optimal
# partitioning under a graph of allowed moves, which is the only way in
# this package to say "the level only ever rises", "peaks and troughs
# alternate", "a change smaller than this is not a change", or "an outlier
# is not a segment".
#
# changepointGA (Li and Lu) is genetic search over changepoint
# configurations, and the reason to want it is not the search but what the
# search allows: an objective that does not decompose over segments. Its
# objective here is the BIC of a regression on segment means with AR(1) (or
# ARMA) errors, the model that autocorrelated series need and that the
# dynamic programmes cannot optimise. In the noise benchmark
# (cpt_noise_benchmark), under AR(1) noise at 0.7 it reported 0.3 false
# changepoints per series, where the median of the other 37 engines was 3.1.
# ---------------------------------------------------------------------------

#' gfpop wrapper: optimal partitioning under a graph of allowed changes
#'
#' Wraps \code{gfpop::gfpop()} (Runge et al. 2023): an exact penalised
#' search for changes in mean, in which a graph says which changes are
#' allowed. That is how a segmentation is told that the level only rises
#' (\code{graph = "isotonic"}), that rises and falls alternate, as in a
#' series of peaks (\code{"updown"}), or that a change smaller than
#' \code{gap} is no change at all (\code{"relevant"}); and with a finite
#' \code{robust_k} the cost is the biweight loss, so a single outlier
#' cannot buy itself a segment. \code{family} changes what is searched for:
#' the rate of counts or of waiting times, or the variance; and with
#' \code{decay} below one a segment falls towards zero instead of staying
#' level, which is the shape of a calcium trace or of a drug washing out.
#'
#' @param x A numeric vector.
#' @param graph The constraint: \code{"std"} (default, none: ordinary
#'   optimal partitioning), \code{"isotonic"} (every change is upward),
#'   \code{"updown"} (upward and downward changes alternate) or
#'   \code{"relevant"} (every change is at least \code{gap} in size).
#' @param penalty Penalty per changepoint, on the scale of the standardised
#'   series (see \code{standardise}). Defaults to the MBIC value
#'   \code{\link{cpt_detect}()} resolves for a series of this length, so
#'   the wrapper and the dispatcher agree.
#' @param gap Smallest allowed change, in the series' own units. Used by
#'   \code{"relevant"} (required to be positive there), and by
#'   \code{"isotonic"} and \code{"updown"} as the smallest rise or fall.
#'   Defaults to 0.
#' @param robust_k Threshold of the biweight loss in noise standard
#'   deviations: a residual larger than this costs no more than one of this
#'   size, so an outlier does not pull a segment's level towards it.
#'   Defaults to \code{Inf}, the plain Gaussian cost; 3 is a common choice.
#' @param standardise Divide the series by its noise standard deviation
#'   (estimated from first differences, which a change barely moves) before
#'   the search. Defaults to \code{TRUE}, which makes the penalty, the gap
#'   and the biweight threshold mean the same thing on any scale; with
#'   \code{FALSE} the penalty is on the series' own squared units, as the
#'   engine takes it.
#' @param family The cost: \code{"gaussian"} (default) for a change in mean,
#'   \code{"poisson"} for counts, \code{"exponential"} for waiting times, or
#'   \code{"variance"} for a change in spread around a constant mean
#'   (\code{cpt_detect(change_in = "var")}). The penalty is on the same
#'   scale for all of them, twice the log-likelihood. For counts more
#'   variable than Poisson, \code{\link{cpt_calibrate}(x, "gfpop", family =
#'   "poisson")} finds the penalty that allows for it.
#' @param decay Factor by which a segment's level shrinks from one
#'   observation to the next, for example \code{0.95}. Defaults to \code{1}:
#'   a constant level. Below one, a change is a jump off the decaying curve,
#'   so \code{graph = "isotonic"} finds the upward jumps only. For
#'   \code{"gaussian"} and \code{"poisson"}; zero must mean nothing, since
#'   that is where a segment decays to.
#' @param ... Passed to \code{gfpop::gfpop()} (\code{weights}).
#'
#' @section What the constraints do to an answer:
#' A constraint changes the question, so it can change the answer in ways
#' that look strange until the constraint is remembered. Under
#' \code{"isotonic"}, a fall cannot be a change, so a series that rises and
#' then falls back is fitted with the rise and a level between the two
#' (the fitted signal, \code{autoplot(fit, show_fit = TRUE)}, shows it).
#' Under \code{"relevant"}, a real change smaller than \code{gap} cannot be
#' fitted directly, and the search may pass through a short intermediate
#' segment to make two allowed jumps instead of one forbidden one. The
#' fitted levels are the engine's constrained (and, with \code{robust_k},
#' robust) estimates, which is why this method populates the fitted signal.
#'
#' @section The robust loss, measured:
#' In the noise benchmark (\code{cpt_noise_benchmark}: changes of two noise
#' standard deviations after 100 and 200 of 300 observations, 10 series per
#' regime), the Gaussian cost reported 2.9 false changepoints per series
#' under \eqn{t_3} noise and 7.3 under heteroskedastic noise; with
#' \code{robust_k = 3}, 0.1 and 0.2, still finding both changes under
#' \eqn{t_3} noise. Under AR(1) noise at 0.7, 11.5 against 1.7: the loss
#' helps there too, but it is not a model of the dependence (see
#' \code{\link{ga_wrapper}()} for one).
#'
#' @return A \code{ggcpt} object whose \code{data} carries the fitted
#'   (constrained) levels as \code{fitted}.
#' @references
#' \insertRef{runge2023gfpop}{ggchangepoint}
#'
#' \insertRef{jewell2020fast}{ggchangepoint}
#' @export
#' @examplesIf requireNamespace("gfpop", quietly = TRUE)
#' set.seed(2026)
#' x <- c(rnorm(100), rnorm(100, 3), rnorm(100, 1))
#' x[c(50, 250)] <- c(12, -10)
#' # two outliers buy themselves segments under the Gaussian cost...
#' gfpop_wrapper(x)$changepoints$cp
#' # ...and not under the biweight loss
#' gfpop_wrapper(x, robust_k = 3)$changepoints$cp
#' # a level that can only rise
#' fit <- gfpop_wrapper(cumsum(rnorm(300, 0.02)), graph = "isotonic")
#' ggplot2::autoplot(fit, show_fit = TRUE)
#' # doses that wash out by 5% per observation
#' level <- c(8 * 0.95^(0:59), 12 * 0.95^(0:89))
#' doses <- gfpop_wrapper(level + rnorm(150, 0, 0.5), decay = 0.95)
#' ggplot2::autoplot(doses, show_fit = TRUE)
#' @family changepoint engines
gfpop_wrapper <- function(x, graph = c("std", "isotonic", "updown",
                                       "relevant"),
                          penalty = NULL, gap = 0, robust_k = Inf,
                          standardise = TRUE,
                          family = c("gaussian", "poisson", "exponential",
                                     "variance"),
                          decay = 1, ...) {
  need_pkg("gfpop")
  graph <- cpt_match_arg(graph)
  family <- cpt_match_arg(family)
  dots <- list(...)
  reject_managed_args(dots, "gfpop", list(
    data = "it is the series, `x`.",
    mygraph = "the wrapper builds the graph from `graph`, `penalty`, `gap`, `robust_k` and `decay`.",
    type = "use `family`."))
  validate_flag(standardise, "standardise")
  validate_scalar(gap, "gap", min = 0)
  if (!identical(robust_k, Inf)) {
    validate_scalar(robust_k, "robust_k", min = 0, min_open = TRUE)
  }
  if (graph == "relevant" && gap <= 0) {
    cpt_abort("`graph = \"relevant\"` forbids changes smaller than `gap`, so ",
              "`gap` must be positive (it is in the series' units).",
              class = "bad_argument")
  }
  if (graph == "std" && gap > 0) {
    cpt_abort("`gap` has no meaning without a constraint: use graph = ",
              "\"relevant\" for a minimum change size.",
              class = "bad_argument")
  }
  validate_scalar(decay, "decay", min = 0, max = 1, min_open = TRUE)
  # The biweight loss is written for squared residuals, and the engine
  # constrains the rate of a waiting time and the inverse of a variance, so
  # "isotonic" there would let the level only fall.
  if (family != "gaussian" && is.finite(robust_k)) {
    cpt_abort("`robust_k` is for `family = \"gaussian\"`.",
              class = "unsupported")
  }
  if (!family %in% c("gaussian", "poisson") &&
      (graph != "std" || decay < 1)) {
    cpt_abort("`graph` and `decay` constrain the level of a \"gaussian\" or ",
              "\"poisson\" series; with `family = \"", family, "\"` the ",
              "search is unconstrained.", class = "unsupported")
  }
  validate_data(x)
  data_vec <- as_uni_vector(x, "gfpop")
  if (family %in% c("poisson", "exponential")) {
    check_family_data(data_vec, family, "gfpop")
  }
  n <- length(data_vec)
  pen_type <- if (is.null(penalty)) "MBIC" else "Manual"
  penalty <- resolve_penalty_model(penalty, data_vec, "gfpop")
  if (is.null(penalty)) penalty <- cpt_penalty("MBIC", n = n, k = 2)
  validate_scalar(penalty, "penalty", min = 0)

  # A decaying level falls to zero, so zero stays where it is.
  centre <- switch(family,
    gaussian = if (decay < 1) 0 else stats::median(data_vec),
    variance = mean(data_vec), 0)
  sigma <- if (standardise && family == "gaussian") noise_sd(data_vec) else 1
  if (!is.finite(sigma) || sigma <= 0) sigma <- 1
  z <- (data_vec - centre) / sigma
  # The engine's cost is minus the log-likelihood for counts and waiting
  # times and twice that for the other two; the penalty is on the second
  # scale throughout, as it is for `pelt`. (It has a negative binomial cost
  # as well, left out: gfpop 1.1.2 estimates the size itself in windows of
  # 100, overwriting its input, and when a window is no more variable than
  # Poisson the estimate is negative and the answer meaningless.)
  engine_penalty <- penalty / if (family %in% c("gaussian", "variance")) 1 else 2
  g_args <- list(type = graph, penalty = engine_penalty,
                 decay = as.numeric(decay))
  if (graph != "std") g_args$gap <- gap / sigma
  if (is.finite(robust_k)) g_args$K <- robust_k
  g <- with_engine_errors(do.call(gfpop::graph, g_args), "gfpop")
  fit <- with_engine_errors(
    do.call(gfpop::gfpop, c(list(
      data = z, mygraph = g,
      type = switch(family, gaussian = "mean", exponential = "exp", family)),
      dots)),
    "gfpop")
  ends <- as.integer(fit$changepoints)
  cps <- ends[ends < n]
  lengths <- diff(c(0L, ends))
  # The engine reports a decaying segment by its last value.
  fitted <- if (family %in% c("gaussian", "poisson")) {
    if (length(fit$parameters) == length(lengths)) {
      rep(fit$parameters, lengths) /
        decay^(rep(ends, lengths) - seq_len(n)) * sigma + centre
    }
  } else if (family != "variance") {
    stats::ave(data_vec, rep(seq_along(lengths), lengths))
  }
  res <- ggcpt_build(
    data_vec, cps, method = "gfpop",
    change_in = if (family == "variance") "var" else "mean",
    penalty = list(type = pen_type, value = penalty),
    fit = fit, call = match.call(), fitted = fitted)
  res$graph <- graph
  res
}

#' WCM wrapper: mean changes in autocorrelated noise
#'
#' Wraps \code{breakfast::sol.wcm()} and \code{breakfast::model.gsa()}: wild
#' contrast maximisation followed by the gappy Schwarz algorithm (Cho and
#' Fryzlewicz 2024). The first lists candidate changepoints in order of
#' strength and keeps the few nested sets that end at a large gap in that
#' order. The second goes through the sets from the largest down and keeps
#' the first in which every changepoint beats an autoregression without it,
#' by Schwarz's criterion. The noise is never modelled as independent, so a
#' run of values above the mean is not taken for a change.
#'
#' @param x A numeric vector.
#' @param min_dist Shortest segment, in observations. Defaults to
#'   \code{NULL}, the engine's rule: 20, or \eqn{10 + \log(n)^{1.1}} if that
#'   is more (from about 3,500 observations). A shorter one lets short
#'   segments through and also more false changepoints: in independent noise
#'   of length 100, 5\% of series reported a change with the default and 25\%
#'   with \code{min_dist = 10} (40 series each).
#' @param max_order Largest autoregressive order considered. Defaults to
#'   \code{10}.
#' @param pen Penalty per parameter in Schwarz's criterion. Defaults to
#'   \code{NULL}, the engine's \eqn{\log(n)^{1.01}}.
#' @param ... Passed to \code{breakfast::sol.wcm()} (\code{M}, \code{Q},
#'   \code{max.iter}).
#'
#' @section Measured:
#' Share of 40 series of 500 observations given exactly the right number of
#' changes, for series with none and with one of two standard deviations,
#' as the lag-1 correlation of the noise grows: 0.98 and 0.98 for
#' independent noise, 0.98 and 1.00 at 0.5, 0.95 and 0.92 at 0.8. For
#' \code{"pelt"} they are 1 and 1, 0.78 and 0.72, 0.07 and 0.10. Shorter
#' series are harder: with 200 observations and a correlation of 0.6 it was
#' right in 0.74 of series with no change and 0.78 of those with a clear one,
#' where \code{"decafs"} gave 0.99 and 0.86. It is fast:
#' 0.7 seconds for 10,000 observations. The search draws no random numbers.
#'
#' @return A \code{ggcpt} object. \code{$fit} is a list with the engine's
#'   candidates (\code{path}) and the chosen model (\code{model}).
#' @references
#' \insertRef{cho2024wcm}{ggchangepoint}
#' @export
#' @examplesIf requireNamespace("breakfast", quietly = TRUE)
#' set.seed(2026)
#' noise <- as.numeric(arima.sim(list(ar = 0.7), n = 400))
#' wcm_wrapper(noise)$changepoints                          # no change
#' wcm_wrapper(noise + rep(c(0, 4), each = 200))$changepoints
#' # against a method that takes the noise for independent
#' nrow(cpt_detect(noise, method = "pelt")$changepoints)
#' @family changepoint engines
wcm_wrapper <- function(x, min_dist = NULL, max_order = 10, pen = NULL,
                        ...) {
  need_pkg("breakfast")
  reject_managed_args(list(...), "wcm", c(
    type = "the method is for changes in a piecewise-constant mean.",
    min.d = "use `min_dist`.",
    p.max = "use `max_order`."))
  if (!is.null(min_dist)) validate_scalar(min_dist, "min_dist", min = 2)
  validate_scalar(max_order, "max_order", min = 1)
  if (!is.null(pen)) validate_scalar(pen, "pen", min = 0)
  validate_data(x)
  data_vec <- as_uni_vector(x, "wcm")
  n <- length(data_vec)
  # Its interval statistics divide by the spread of the values.
  if (is_constant(data_vec)) {
    return(ggcpt_build(data_vec, integer(0), method = "wcm",
                       change_in = "mean",
                       penalty = list(type = "gappy Schwarz",
                                      value = NA_real_),
                       fit = NULL, call = match.call()))
  }
  path <- tryCatch(
    with_engine_errors(breakfast::sol.wcm(data_vec, type = "const",
                                          min.d = min_dist, ...), "wcm"),
    error = function(e) {
      # With a single candidate the engine loses its table's second
      # dimension, which is how it says the series is too short.
      if (!grepl("too short|less than two dimensions", conditionMessage(e))) {
        stop(e)
      }
      d <- min_dist %||% max(20, 10 + ceiling(log(n)^1.1))
      cpt_abort("`wcm` has too few candidates to choose from in ", n,
                " observations with segments of at least ", d, ": it needs ",
                "about ", ceiling(3.5 * d), ". Lower `min_dist`, or use a ",
                "method made for short series.", class = "short_series",
                data = list(n = n))
    })
  if (is.null(pen)) pen <- log(n)^1.01
  model <- with_engine_errors(breakfast::model.gsa(path, p.max = max_order,
                                                   pen = pen), "wcm")
  ggcpt_build(
    data_vec, as.integer(model$cpts), method = "wcm", change_in = "mean",
    penalty = list(type = "gappy Schwarz", value = as.numeric(pen)),
    fit = list(path = path, model = model), call = match.call())
}

#' Genetic-algorithm wrapper: mean changes under autocorrelated errors
#'
#' Wraps \code{changepointGA::cptga()} and \code{cptgaisl()}: a genetic
#' algorithm searches over changepoint configurations for the one that
#' minimises the BIC of a regression on the segment means whose errors
#' follow an AR(1) process (or an ARMA process whose orders are chosen
#' with the configuration). That objective does not decompose over
#' segments, because the error process runs across the changes, so the
#' exact dynamic programmes behind \code{"pelt"} and \code{"fpop"} cannot
#' optimise it; a stochastic search can. The point is the model: a series
#' whose noise is autocorrelated is segmented with a model that says so.
#'
#' @param x A numeric vector.
#' @param errors The error process: \code{"ar1"} (default; the engine's
#'   \code{arima_bic}) or \code{"arma"} (\code{arima_bic_order_pq}: AR and
#'   MA orders from 0 to \code{max_order}, chosen by the same search).
#' @param islands Number of island populations. Defaults to 1, a single
#'   population (\code{cptga()}); more runs the island model
#'   (\code{cptgaisl()}), which searches more widely at a few times the
#'   cost.
#' @param min_dist Shortest segment, in observations. Defaults to 2.
#' @param max_order For \code{errors = "arma"}, the largest AR and MA order
#'   considered. Defaults to 2.
#' @param seed Optional seed. The search is random, so without one two runs
#'   can differ. The seed is scoped to the call: the caller's random number
#'   stream is restored afterwards (the engine's own \code{seed} argument
#'   would reset it).
#' @param ... Passed to the engine: \code{popSize}, \code{maxgen},
#'   \code{maxconv}, \code{pcrossover}, \code{pmutation},
#'   \code{pchangepoint}, \code{mmax}, ...
#'
#' @section What the search costs and what it buys:
#' The engine stops after \code{maxconv} generations without improvement
#' (5,000 for a single population, 100 migrations for islands), so it is
#' slow beside the dynamic programmes: in \code{cpt_runtimes}, 8.4 seconds
#' for 1,000 observations with four changes, and beyond the two-minute limit
#' at 10,000. What the model buys shows in the noise benchmark
#' (\code{cpt_noise_benchmark}: changes of two noise standard deviations
#' after 100 and 200 of 300 observations, 10 series per regime): under AR(1)
#' noise at 0.7 it reported 0.3 false changepoints per series, where the
#' median of the other 37 engines measured was 3.1 and 29 of them reported
#' at least one, while finding 1.2 of the two changes; under independent,
#' heavy-tailed and heteroskedastic noise it found both, with no false
#' ones. Engine warnings and printed errors about the ARMA fits (a
#' candidate's likelihood not converging, a non-stationary candidate) are
#' a normal part of the search and are not passed on.
#'
#' @return A \code{ggcpt} object; \code{$ar_order} and \code{$ma_order} hold
#'   the error orders the search chose for \code{errors = "arma"}.
#' @references
#' \insertRef{li2024changepointga}{ggchangepoint}
#'
#' \insertRef{lu2010mdl}{ggchangepoint}
#' @export
#' @examplesIf requireNamespace("changepointGA", quietly = TRUE)
#' set.seed(2026)
#' e <- as.numeric(arima.sim(list(ar = 0.5), n = 200))
#' x <- e + c(rep(0, 100), rep(1.5, 100))
#' ga_wrapper(x, seed = 1)$changepoints
#' @family changepoint engines
ga_wrapper <- function(x, errors = c("ar1", "arma"), islands = 1,
                       min_dist = 2, max_order = 2, seed = NULL, ...) {
  need_pkg("changepointGA")
  errors <- cpt_match_arg(errors)
  dots <- list(...)
  reject_managed_args(dots, "ga", list(
    ObjFunc = "it is set by `errors`.",
    N = "it is the length of `x`.",
    Xt = "it is the series, `x`.",
    XMat = "the regression is on the segment means alone.",
    prange = "it is set by `max_order`.",
    option = "it is set by `errors`.",
    numIslands = "use `islands`.",
    minDist = "use `min_dist`.",
    seed = "use `seed`, which is scoped to the call.",
    parallel = "the package parallelises across series, not inside a fit.",
    nCore = "the package parallelises across series, not inside a fit.",
    monitoring = "the search is not narrated."))
  # Every other argument goes to the engine, and cptga()'s own `...` goes
  # on to the objective, which ignored a misspelt name: `popsize = 50` ran
  # the default population of 200 without a word. The engine's arguments
  # are a closed list, so anything outside it is refused by name.
  engine_args <- setdiff(union(names(formals(changepointGA::cptga)),
                               names(formals(changepointGA::cptgaisl))),
                         c("...", "ObjFunc", "N", "prange", "option",
                           "numIslands", "minDist", "seed", "parallel",
                           "nCore", "monitoring"))
  nm <- names(dots) %||% rep("", length(dots))
  unknown <- nm[!nm %in% engine_args]
  if (length(unknown)) {
    shown <- ifelse(nzchar(unknown), paste0("`", unknown, "`"),
                    "an unnamed argument")
    cpt_abort("`ga` does not take ", paste(unique(shown), collapse = ", "),
              ". Its own arguments are `errors`, `islands`, `min_dist`, ",
              "`max_order` and `seed`; the engine's are ",
              paste0("`", engine_args, "`", collapse = ", "), ".",
              class = "bad_argument")
  }
  validate_scalar(islands, "islands", min = 1)
  validate_scalar(min_dist, "min_dist", min = 1)
  validate_scalar(max_order, "max_order", min = 0)
  validate_data(x)
  data_vec <- as_uni_vector(x, "ga")
  n <- length(data_vec)
  if (n < 2 * min_dist + 1) {
    cpt_abort("`ga` needs more than twice `min_dist` observations (", n,
              " given).", class = "short_series", data = list(n = n))
  }
  local_seed(seed)
  args <- c(list(N = n, XMat = matrix(1, n, 1), Xt = data_vec,
                 minDist = as.integer(min_dist), parallel = FALSE),
            dots)
  if (errors == "ar1") {
    args$ObjFunc <- changepointGA::arima_bic
    args$option <- "cp"
  } else {
    args$ObjFunc <- changepointGA::arima_bic_order_pq
    args$option <- "both"
    args$prange <- list(ar = c(0, as.integer(max_order)),
                        ma = c(0, as.integer(max_order)))
  }
  engine <- if (islands > 1) {
    args$numIslands <- as.integer(islands)
    changepointGA::cptgaisl
  } else {
    changepointGA::cptga
  }
  # The ARMA objective fits candidates with stats::arima() inside try(),
  # which prints each failed candidate ("non-stationary AR part from CSS")
  # to the console: part of the search, not a message for the caller.
  old_try <- options(try.outFile = nullfile())
  on.exit(options(old_try), add = TRUE)
  fit <- with_engine_errors(suppressWarnings(do.call(engine, args)), "ga")
  chrom <- as.numeric(fit@overbestchrom)
  m <- as.integer(chrom[1])
  skip <- if (errors == "arma") 3L else 1L
  # The objective puts each shift after its location: on a clean step after
  # observation 60, arima_bic() is lowest at 60 (-549, against +1.4 at 61).
  # That is this package's convention already. The engine's simulator,
  # ts_sim(), starts a shift AT `CpLoc` instead, which is the trap: a first
  # draft of this wrapper read the simulator's convention, subtracted one,
  # and test-060-convention.R caught every location one early.
  taus <- if (m > 0) as.integer(chrom[skip + seq_len(m)]) else integer(0)
  res <- ggcpt_build(
    data_vec, taus, method = "ga", change_in = "mean",
    penalty = list(type = "BIC", value = NA_real_),
    fit = fit, call = match.call())
  res$fitness <- as.numeric(fit@overbestfit)
  if (errors == "arma") {
    res$ar_order <- as.integer(chrom[2])
    res$ma_order <- as.integer(chrom[3])
  }
  res
}
