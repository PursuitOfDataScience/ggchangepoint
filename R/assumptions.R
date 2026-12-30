# ---------------------------------------------------------------------------
# The assumption report.
#
# Twelve passes of measurement found no broken estimator in the engines;
# every failure was a violated assumption the package did not mention. Under
# AR(1) noise sixteen of forty-two engines report more than five spurious
# changepoints, `pelt` on data multiplied by ten reports 139, and a
# sequential test run offline reports n / arl0 by construction. The check
# that the independence assumption fails has 100% power at n = 300; every
# automatic correction measured costs about one true changepoint for every
# one or two false ones it removes. So the package reports, names the
# alternatives with what they cost, and stops: which side of that trade a
# user wants is not something it can decide for them.
# ---------------------------------------------------------------------------

# Internal: residual dependence of a segmentation. Ljung-Box on the
# within-segment residuals (lag 10, or n / 5 for a short series) and their
# lag-1 autocorrelation. Measured (§201): the check rejects in 48 of 48
# replicate-engine combinations under AR(1), rho = 0.7, even for an engine
# that fitted fourteen changepoints into the dependence.
#' @noRd
residual_dependence <- function(value, cps, fitted = NULL, lag = NULL) {
  n <- length(value)
  if (n < 12L) return(NULL)
  if (is.null(fitted) || length(fitted) != n) {
    fitted <- rep(NA_real_, n)
    bounds <- c(0L, sort(cps), n)
    for (s in seq_len(length(bounds) - 1L)) {
      rows <- (bounds[s] + 1L):bounds[s + 1L]
      fitted[rows] <- mean(value[rows], na.rm = TRUE)
    }
  }
  r <- value - fitted
  r <- r[is.finite(r)]
  if (length(r) < 12L || stats::sd(r) == 0) return(NULL)
  lag <- lag %||% max(1L, min(10L, floor(length(r) / 5)))
  lb <- tryCatch(stats::Box.test(r, lag = lag, type = "Ljung-Box"),
                 error = function(e) NULL)
  if (is.null(lb)) return(NULL)
  acf1 <- tryCatch(stats::acf(r, lag.max = 1, plot = FALSE)$acf[2],
                   error = function(e) NA_real_)
  list(p_value = unname(lb$p.value), statistic = unname(lb$statistic),
       lag = lag, acf1 = acf1)
}

# Internal: put the residual dependence on a finished fit. Recorded, not
# warned: autocorrelated residuals are most real series, and a warning on
# every one would be tuned out within a week. cpt_assumptions() and
# cpt_report() read it.
#' @noRd
attach_dependence <- function(res) {
  dep <- residual_dependence(res$data$value, res$changepoints$cp,
                             fitted = residual_signal(res))
  if (!is.null(dep)) {
    res$diagnostics <- c(res$diagnostics %||% list(),
                         list(residual_dependence = dep))
  }
  res
}

# Internal: the argument of each engine that selects its noise or error
# model (§189), read from the wrappers' formals (a test keeps it in step).
# The fix for a violated assumption is often one of these, on the engine
# already chosen.
#' @noRd
noise_model_args <- function() {
  c(pelt = "change_in", binseg = "change_in", segneigh = "change_in",
    amoc = "change_in", smuce = "family", hsmuce = "family",
    nsp = "variant", fastcpd = "family", fmean = "robust",
    envcpt = "models", cpm = "cpm_type", decafs = "model_param",
    kcp = "running_stat")
}

# Internal: the argument that governs each engine's false-alarm rate
# (§210.2), and whether its default should grow with the series (a rate per
# observation does; a global level does not).
#' @noRd
rate_args <- function() {
  tibble::tribble(
    ~method,    ~rate_arg,        ~scales_with_n,
    "cpm",      "arl0",           TRUE,
    "nsp",      "alpha",          FALSE,
    "smuce",    "alpha",          FALSE,
    "hsmuce",   "alpha",          FALSE,
    "ocd",      "patience",       TRUE,
    "pettitt",  "alpha",          FALSE,
    "buishand", "alpha",          FALSE,
    "snht",     "alpha",          FALSE,
    "kcp",      "alpha",          FALSE,
    "hdcov",    "alpha",          FALSE,
    "network",  "alpha",          FALSE,
    "fmean",    "alpha",          FALSE,
    "fcov",     "alpha",          FALSE,
    "bcp",      "prob_threshold", FALSE,
    "beast",    "prob_threshold", FALSE,
    "bocpd",    "hazard",         FALSE,
    "kernel",   "alpha",          FALSE,
    "sbs",      "alpha",          FALSE
  )
}

# Internal: how many changepoints an engine can return, where that is fixed
# by construction (§184.3): the single-change designs, and the two whose
# count is an argument with a default of one.
#' @noRd
max_cp_table <- function() {
  c(amoc = 1L, pettitt = 1L, buishand = 1L, snht = 1L, segmented = 1L,
    mcp = 1L)
}

# Internal: the workhorses (§186.2): mature, fast, widely cited, correct on
# the common case. A judgement, recorded as one, which the recommender uses
# to break ties instead of sorting by name.
#' @noRd
general_purpose_methods <- function() {
  c("pelt", "binseg", "fpop", "wbs", "wbs2", "not", "mosum")
}

# Internal: a measured table shipped with the package, or NULL before it
# exists.
#' @noRd
measured_data <- function(name) {
  tryCatch(getExportedValue("ggchangepoint", name), error = function(e) NULL)
}

# Internal: is this engine's answer independent of the data's units, as
# measured by the invariance probe? NA when unmeasured.
#' @noRd
scale_invariant <- function(method) {
  inv <- measured_data("cpt_invariances")
  if (is.null(inv) || !method %in% inv$method) return(NA)
  isTRUE(inv$scale_invariant[match(method, inv$method)])
}

# Internal: the one warning §179.3 asked for. A scale-sensitive engine
# (measured) given a series whose noise is far from unit scale answers a
# different question than it appears to: `pelt` returns 139 changepoints on
# data multiplied by ten, and none on data divided by ten.
#' @noRd
warn_scale_sensitive <- function(x, method, change_in) {
  if (!identical(change_in, "mean")) return(invisible(FALSE))
  inv <- scale_invariant(method)
  if (!identical(inv, FALSE)) return(invisible(FALSE))
  v <- if (is.matrix(x) || is.data.frame(x)) as.numeric(as.matrix(x)[, 1]) else
    as.numeric(x)
  s <- noise_sd(v)
  if (!is.finite(s) || s == 0 || (s > 0.5 && s < 2)) return(invisible(FALSE))
  cpt_warn("`", method, "` is scale-sensitive for a change in mean (its cost ",
           "assumes unit noise), and this series' noise standard deviation ",
           "is about ", format(signif(s, 2)), ". On data ten times larger ",
           "it over-segments badly; on data ten times smaller it finds ",
           "nothing. Standardise the series first (e.g. `x / ",
           format(signif(s, 2)), "`)", meanvar_remedy(method), ".",
           class = "scale_sensitive",
           data = list(method = method, noise_sd = s))
  invisible(TRUE)
}

# Internal: the second remedy for a scale-sensitive fit, where it exists.
# `change_in = "meanvar"` estimates the noise per segment, but only the
# changepoint engines offer it: for fpop, envcpt, geomcp and var the advice
# was a call that is refused.
#' @noRd
meanvar_remedy <- function(method) {
  if ("meanvar" %in% method_change_in_support()[[method]]) {
    ", or use `change_in = \"meanvar\"`, which estimates the noise per segment"
  } else {
    ""
  }
}

# Internal: the dependence-aware alternatives, with what they cost, from the
# noise benchmark when it has been measured and from §213's measurement
# otherwise.
#' @noRd
dependence_alternatives <- function(method, n = 300) {
  bench <- measured_data("cpt_noise_benchmark")
  if (!is.null(bench)) {
    ar <- bench[bench$regime == "ar1", , drop = FALSE]
    ar <- ar[is.finite(ar$fp) & is.finite(ar$hits), , drop = FALSE]
    # False alarms at this length, not only at the benchmark's 300.
    at_n <- vapply(seq_len(nrow(ar)), function(i) {
      r <- null_rate(ar$method[i], n, "ar1", ar$setting[i])
      if (is.null(r)) NA_real_ else r$value
    }, numeric(1))
    ar$fp <- pmax(ar$fp, at_n, na.rm = TRUE)
    best <- ar[ar$fp <= 1, , drop = FALSE]
    best <- best[order(-best$hits, best$fp), , drop = FALSE]
    best <- utils::head(best, 3)
    if (nrow(best)) {
      return(paste0(best$call, " (", format(round(best$fp, 2)),
                    " false per series, ", format(round(best$hits, 2)),
                    " of 2 real changes found)", collapse = "; "))
    }
  }
  paste0("decafs and envcpt model autocorrelated noise (measured at ",
         "n = 500, AR(1) rho = 0.7: no spurious changepoints on pure noise, ",
         "at the cost of finding 0.67 and 1.08 of 2 real changes where pelt ",
         "finds 1.75)")
}

#' Check the assumptions behind a segmentation
#'
#' A short report on whether the result's assumptions look violated for
#' this series, what that does to the answer, and what would model it. It
#' reports and does not act: every automatic correction measured trades
#' true changepoints for false ones, and which side of that trade matters is
#' the analyst's decision.
#'
#' @param fit A \code{ggcpt} object.
#' @param lag Lag for the Ljung-Box test. Defaults to \code{10}, or
#'   \code{n / 5} for a short series.
#' @return A \code{ggcpt_assumptions} tibble with one row per check:
#'   \code{component}, \code{value}, \code{flag} (\code{TRUE} when the check
#'   raises a concern), \code{detail} and \code{advice}. The components:
#'   \describe{
#'     \item{\code{residual_dependence}}{Ljung-Box p-value on the
#'       within-segment residuals (and their lag-1 autocorrelation in
#'       \code{detail}). Flagged below 0.05. Autocorrelated noise is the
#'       commonest reason for spurious changepoints.}
#'     \item{\code{scale_sensitivity}}{the noise standard deviation, flagged
#'       when the engine's answer depends on the data's units (measured) and
#'       the noise is far from unit scale.}
#'     \item{\code{expected_false_positives}}{how many changepoints the
#'       method is expected to report on this much pure noise: \code{n /
#'       arl0} for \code{cpm}, the target of a \code{\link{cpt_calibrate}()}
#'       penalty, and the rate measured in \code{\link{cpt_null_sizes}}
#'       otherwise: on autocorrelated noise if the residuals are
#'       autocorrelated, on independent noise if not. The table holds each
#'       method at its default penalty, so for a fit with a penalty or an
#'       engine argument of your own the answer is \code{NA}. Flagged above
#'       one.}
#'     \item{\code{count_plausibility}}{reported changepoints per hundred
#'       observations, flagged above one: more than \code{n / 100} is more
#'       often misconfiguration than a finding.}
#'     \item{\code{data_type}}{what the series looks like (continuous,
#'       counts, binary, proportions), flagged when a Gaussian cost is fitted
#'       to non-Gaussian data.}
#'   }
#' @seealso \code{\link{cpt_report}()}, which prints this;
#'   \code{\link{cpt_robustness}()} for the answer under other noise models.
#' @export
#' @family inference
#' @examples
#' set.seed(1)
#' ar <- as.numeric(arima.sim(list(ar = 0.7), 300))
#' cpt_assumptions(cpt_detect(ar, method = "pelt"))
cpt_assumptions <- function(fit, lag = NULL) {
  if (!is_ggcpt(fit)) {
    cpt_abort("`fit` must be a ggcpt object.", class = "bad_argument")
  }
  if (!is.null(lag)) validate_scalar(lag, "lag", min = 1)
  v <- fit$data$value
  n <- length(v)
  k <- nrow(fit$changepoints)
  method <- scalar_chr(fit$method)
  calibrated <- identical(scalar_chr(fit$penalty$type), "calibrated")
  allowed_for <- calibrated && fit$penalty$noise %in% c("ar", "block")
  rows <- list()
  add <- function(component, value, flag, detail, advice = NULL) {
    rows[[length(rows) + 1L]] <<- tibble::tibble(
      component = component, value = as.numeric(value),
      flag = as.logical(flag), detail = detail,
      advice = advice %||% NA_character_)
  }

  dep <- residual_dependence(v, fit$changepoints$cp,
                             fitted = residual_signal(fit), lag = lag)
  # A lag at or past the number of residuals gives Box.test() nothing to
  # test and an NA p-value, which `if (flagged)` below met as "missing
  # value where TRUE/FALSE needed".
  if (!is.null(dep) && !is.finite(dep$p_value)) {
    add("residual_dependence", NA_real_, NA,
        paste0("Ljung-Box at lag ", dep$lag, " is undefined for ",
               sum(is.finite(v)), " residuals; use a smaller `lag`"))
  } else if (is.null(dep)) {
    add("residual_dependence", NA_real_, NA,
        "too few residuals to test")
  } else {
    dependent <- dep$p_value < 0.05
    flagged <- dependent && !allowed_for
    add("residual_dependence", dep$p_value, flagged,
        paste0("Ljung-Box at lag ", dep$lag, "; lag-1 autocorrelation ",
               format(round(dep$acf1, 2)),
               if (dependent && allowed_for) {
                 ", which the calibrated penalty allows for"
               }),
        if (flagged) paste0("The residuals are autocorrelated, the ",
                            "commonest cause of spurious changepoints. ",
                            if (can_calibrate(method)) {
                              "cpt_calibrate() finds a penalty that allows for it. "
                            },
                            dependence_alternatives(method, n)))
  }

  s <- noise_sd(v)
  inv <- scale_invariant(method)
  sens <- !calibrated && identical(inv, FALSE) &&
    identical(scalar_chr(fit$change_in), "mean")
  far <- is.finite(s) && s > 0 && (s <= 0.5 || s >= 2)
  add("scale_sensitivity", s, sens && far,
      paste0("noise sd ", format(signif(s, 3)), "; ",
             if (calibrated) "the penalty was calibrated in these units"
             else if (is.na(inv)) "scale behaviour of this engine not measured"
             else if (sens) "this engine's cost assumes unit noise"
             else "this engine's answer does not depend on the units"),
      if (sens && far) paste0("Standardise the series", meanvar_remedy(method),
                              "."))

  efp <- expected_false_positives(
    fit, dependent = !is.null(dep) && isTRUE(dep$p_value < 0.05))
  add("expected_false_positives", efp$value, isTRUE(efp$value > 1),
      efp$detail,
      if (isTRUE(efp$value > 1)) efp$advice)

  rate <- k / max(1, n / 100)
  add("count_plausibility", rate, rate > 1 && k >= 3,
      paste0(k, " changepoint", if (k != 1L) "s", " in ", n,
             " observations (",
             format(round(100 * k / n, 2)), " per hundred)"),
      if (rate > 1 && k >= 3) {
        paste0("More than one changepoint per hundred observations is ",
               "more often a penalty on the wrong scale or dependent noise ",
               "than a finding; check the two rows above.")
      })

  type <- detect_data_type(v)
  fam <- fit$family %||% "gaussian"
  gauss_misfit <- type %in% c("binary", "counts", "proportion") &&
    fam == "gaussian" && !method %in% distribution_free_methods()
  add("data_type", NA_real_, gauss_misfit,
      paste0("looks ", type, "; family ", fam),
      if (gauss_misfit) {
        paste0("Refit with family = \"",
               if (type == "counts") "poisson" else "binomial",
               "\" (see cpt_families()) or a distribution-free method.")
      })

  out <- do.call(rbind, rows)
  structure(out, class = c("ggcpt_assumptions", class(tibble::tibble())),
            method = method)
}

# Internal: how many changes a method reports per series of pure noise, at a
# setting of its noise-model argument, in a noise regime. Read off the
# measured lengths on log scales; a length outside them gets the rate at the
# nearest one, and `n` in the answer says which. NULL when not measured.
#' @noRd
null_rate <- function(method, n, noise = "iid", setting = "default") {
  tab <- measured_data("cpt_null_sizes")
  if (is.null(tab)) return(NULL)
  t <- tab[tab$method == method & tab$noise == noise &
             tab$setting == setting, , drop = FALSE]
  if (!nrow(t)) return(NULL)
  t <- t[order(t$n), , drop = FALSE]
  at <- min(max(n, t$n[1]), t$n[nrow(t)])
  value <- if (nrow(t) == 1L) t$mean_fp else {
    expm1(stats::approx(log(t$n), log1p(t$mean_fp), xout = log(at))$y)
  }
  list(value = value, n = at, reps = min(t$reps))
}

# Internal: the expected number of false positives for this fit's engine at
# this length, and where the number comes from.
#' @noRd
expected_false_positives <- function(fit, dependent = FALSE) {
  n <- nrow(fit$data)
  method <- scalar_chr(fit$method)
  efp <- fit$diagnostics$expected_false_positives
  if (is.numeric(efp) && length(efp) == 1L) {
    return(list(value = efp,
                detail = paste0("n / arl0 = ", format(signif(efp, 3)),
                                " for a sequential test run over the series"),
                advice = "Raise `arl0` (cpm's default now scales with n)."))
  }
  if (identical(method, "nsp")) {
    a <- fit$penalty$value
    if (is.numeric(a) && is.finite(a)) {
      return(list(value = a, detail = paste0(
        "at most one false region with probability ", format(a),
        " (NSP's global level)"), advice = NA_character_))
    }
  }
  if (identical(scalar_chr(fit$penalty$type), "calibrated")) {
    a <- fit$penalty$target
    if (is.numeric(a) && length(a) == 1L) {
      return(list(value = a, detail = paste0(
        "at most ", format(a), " of series without a change get one ",
        "(calibrated penalty)"), advice = NA_character_))
    }
  }
  if (identical(scalar_chr(fit$penalty$type), "permutation") && !dependent &&
      is.numeric(fit$penalty$target)) {
    a <- fit$penalty$target
    return(list(value = a, detail = paste0(
      "at most ", format(a), " of sequences without a change get one ",
      "(permutation penalty)"), advice = NA_character_))
  }
  # The table holds each method as cpt_detect() runs it by default. A fit
  # with a penalty, a minimum segment or an engine argument of its own is
  # another procedure, and quoting the default's rate for it was wrong.
  call_args <- if (is.call(fit$call)) names(as.list(fit$call)) else NULL
  own <- length(setdiff(names(fit$engine_args), "seed")) > 0L ||
    any(c("penalty", "min_segment", "min_effect") %in% call_args) ||
    !(fit$family %||% "gaussian") %in% c("gaussian", NA)
  noise <- if (dependent) "ar1" else "iid"
  r <- if (n_coordinates(fit) == 1L) null_rate(method, n, noise)
  if (is.null(r)) {
    return(list(value = NA_real_, detail = "not measured for this method",
                advice = NA_character_))
  }
  if (own) {
    return(list(value = NA_real_, detail = paste0(
      "measured for `", method, "` at its default settings, which this fit ",
      "does not use"), advice = NA_character_))
  }
  list(value = r$value,
       detail = paste0(
         format(round(r$value, if (r$value < 1) 2 else 1)),
         " per series of ",
         if (dependent) "autocorrelated noise (lag-1 correlation 0.7)" else
           "independent noise",
         " at n = ", format(r$n, big.mark = ","), ", at the method's ",
         "default penalty"),
       advice = paste0("This method reports changepoints on pure noise of ",
                       "this length. ", if (can_calibrate(method)) {
                         "cpt_calibrate() finds a penalty that does not; "
                       }, "cpt_recommend(fit = ) names methods that need ",
                       "no such correction."))
}

#' @rdname cpt_assumptions
#' @param x A \code{ggcpt_assumptions} object.
#' @param ... Ignored.
#' @export
print.ggcpt_assumptions <- function(x, ...) {
  cat("ggcpt_assumptions (method: ", attr(x, "method") %||% "?", ")\n",
      sep = "")
  for (i in seq_len(nrow(x))) {
    mark <- if (isTRUE(x$flag[i])) "!" else if (is.na(x$flag[i])) "?" else
      " "
    cat(" ", mark, " ", formatC(x$component[i], width = -25), " ",
        x$detail[i], "\n", sep = "")
    if (isTRUE(x$flag[i]) && !is.na(x$advice[i])) {
      cat(paste0("      ", strwrap(x$advice[i], width = 70), collapse = "\n"),
          "\n", sep = "")
    }
  }
  if (!any(x$flag %in% TRUE)) {
    cat("\nNo assumption check raised a concern.\n")
  }
  invisible(x)
}

#' @rdname cpt_assumptions
#' @export
tidy.ggcpt_assumptions <- function(x, ...) {
  tibble::as_tibble(x)
}

# Internal: the registry columns that come from measurement rather than
# construction (§214.2), as columns for cpt_methods(). Each is NA for a
# method the measurement did not cover (a registered one, or an engine that
# could not run where the tables were built).
#   scale_invariant  same answer at x, 10x and 0.1x (§179)
#   sequential       the answer depends on the direction of time: the
#                    reversal test fails, as it must for an online
#                    detector (§184.2)
#   max_cp           changepoints the method can return, when fixed by
#                    construction (§184.3), NA when unbounded
#   tier             "general" for the workhorses, "specialised" otherwise
#                    (§186.2)
#   noise_model_arg  the argument that selects the noise model (§189)
#   rate_arg         the argument that sets the false-alarm rate (§210.2)
#   cost             "fast", "moderate" or "slow" at n = 10,000 (§208)
#   max_n            the longest series the runtime table saw it finish
#                    within its time cap
#' @noRd
measured_registry_columns <- function(methods) {
  inv <- measured_data("cpt_invariances")
  rt <- measured_data("cpt_runtimes")
  ra <- rate_args()
  pick <- function(tab, col, default = NA) {
    if (is.null(tab)) return(rep(default, length(methods)))
    v <- tab[[col]][match(methods, tab$method)]
    v
  }
  cost <- rep(NA_character_, length(methods))
  max_n <- rep(NA_real_, length(methods))
  if (!is.null(rt)) {
    for (i in seq_along(methods)) {
      r <- rt[rt$method == methods[i], , drop = FALSE]
      if (!nrow(r)) next
      ok <- r[r$status == "ok" & is.finite(r$seconds), , drop = FALSE]
      # 0: it did not finish the shortest length within the time cap. A
      # method that only errored was not measured, which is NA.
      max_n[i] <- if (nrow(ok)) max(ok$n) else
        if (any(r$status == "timeout")) 0 else NA_real_
      if (!nrow(ok) && !any(r$status == "timeout")) next
      s10k <- ok$seconds[ok$n == 1e4]
      cost[i] <- if (!length(s10k)) "slow" else if (s10k < 1) "fast" else
        if (s10k < 10) "moderate" else "slow"
    }
  }
  mc <- max_cp_table()
  tibble::tibble(
    scale_invariant = as.logical(pick(inv, "scale_invariant")),
    sequential = as.logical(pick(inv, "sequential")),
    max_cp = unname(ifelse(methods %in% names(mc), mc[methods], NA_integer_)),
    tier = ifelse(methods %in% general_purpose_methods(), "general",
                  "specialised"),
    noise_model_arg = unname(noise_model_args()[methods]),
    rate_arg = ra$rate_arg[match(methods, ra$method)],
    cost = cost,
    max_n = max_n
  )
}
