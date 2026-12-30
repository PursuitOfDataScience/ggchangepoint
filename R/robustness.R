# ---------------------------------------------------------------------------
# Robustness to the noise model.
#
# The package had two tools for "should I trust this changepoint?", and
# both perturb something that is not the cause of the commonest error:
# cpt_consensus() varies the algorithm and cpt_stability() the sample, and a
# false positive from autocorrelated noise is a feature of the realised
# noise path, which every algorithm and every resample reproduce. Varying
# the noise model is the axis that touches the cause: measured on pure
# AR(1) noise, the alternative setting removed 80% of `smuce`'s artifacts
# (family = "hsmuce") and 95% of `nsp`'s (variant = "selfnorm"). It is a
# graded signal, not a verdict on any one changepoint, so the output is the
# set difference, not a score.
# ---------------------------------------------------------------------------

# Internal: each method's noise-model settings to sweep, default first. The
# argument names are noise_model_args()'s; a test keeps them in step with
# the wrappers' formals.
#' @noRd
noise_model_settings <- function() {
  cp <- list(`change_in = "mean"` = list(change_in = "mean"),
             `change_in = "meanvar"` = list(change_in = "meanvar"))
  list(
    pelt = cp, binseg = cp, segneigh = cp, amoc = cp,
    smuce = list(`family = "gauss"` = list(family = "gauss"),
                 `family = "hsmuce"` = list(family = "hsmuce")),
    hsmuce = list(`family = "hsmuce"` = list(family = "hsmuce"),
                  `family = "gauss"` = list(family = "gauss")),
    nsp = list(`variant = "poly"` = list(variant = "poly"),
               `variant = "selfnorm"` = list(variant = "selfnorm"),
               `variant = "ar"` = list(variant = "ar")),
    fastcpd = list(`family = "mean"` = list(family = "mean"),
                   `family = "meanvariance"` =
                     list(family = "meanvariance")),
    fmean = list(`robust = FALSE` = list(robust = FALSE),
                 `robust = TRUE` = list(robust = TRUE)),
    cpm = list(`cpm_type = "Mann-Whitney"` = list(cpm_type = "Mann-Whitney"),
               `cpm_type = "Student"` = list(cpm_type = "Student"),
               `cpm_type = "Lepage"` = list(cpm_type = "Lepage"))
  )
}

#' Does a changepoint survive a change of noise model?
#'
#' Re-runs a detector under each setting of its noise-model argument
#' (\code{family} for \pkg{stepR}'s SMUCE, \code{variant} for NSP, the cost
#' for the \pkg{changepoint} engines, ...) and reports which changepoints
#' appear under every setting and which only under some. A changepoint that
#' survives a change of noise model is evidence; one that survives a
#' bootstrap (\code{\link{cpt_stability}()}) or a change of algorithm
#' (\code{\link{cpt_consensus}()}) may only be a feature of the noise, which
#' resampling and other algorithms reproduce.
#'
#' @param x A numeric series, or a \code{ggcpt} fit. A fit is its own
#'   reference: its changepoints are the ones examined, and the other noise
#'   models are run on its series with everything else it was made with
#'   (penalty, constraints, engine arguments).
#' @param method The detector, when \code{x} is a series.
#' @param over What to vary. Only \code{"noise_model"} for now.
#' @param settings Optional named list of settings, each a list of
#'   arguments for \code{\link{cpt_detect}()}, replacing the method's own
#'   sweep. For a series the first is the reference; for a fit they are all
#'   alternatives to it.
#' @param margin Positions within which two changepoints count as the same.
#'   Defaults to \code{5}.
#' @param seed Optional seed, scoped to this call.
#' @param ... Further arguments for every \code{cpt_detect()} call. One that
#'   states the noise model of a series (\code{family}, or what the method's
#'   sweep varies) makes that model the reference, as for a fit.
#' @return A \code{ggcpt_robustness} object: a list with \code{settings}
#'   (one row per setting: \code{setting}, \code{n_cp} (\code{NA} for one
#'   that failed), \code{powered} and \code{error}), \code{changepoints}
#'   (one row per changepoint of the
#'   reference setting: \code{cp}, \code{found_by} (how many other powered
#'   settings find it within \code{margin}), \code{of} (how many powered
#'   alternatives there are) and \code{survives}, \code{NA} when no
#'   alternative had the power to say; with \code{cp_index} when the series
#'   has a time index), \code{union} and
#'   \code{intersection} (distinct locations found by any and by every
#'   powered setting) and \code{fits}. With \code{print()} and
#'   \code{autoplot()}.
#'
#' @section Powerless settings are reported, not counted:
#' A setting that finds nothing where the reference finds several is not a
#' vote against them: measured, NSP's \code{variant = "ar"} removes the
#' false positives of autocorrelated noise by removing detection altogether
#' (0 of 2 real changes found). Such a setting is marked
#' \code{powered = FALSE} and left out of \code{found_by}.
#'
#' @section Which alternatives a fit is given:
#' Those of its method's sweep that differ from its own setting and ask the
#' same question. A change in variance is compared with \code{"meanvar"}, not
#' with a search for changes in the mean, and a Poisson fit with Gaussian
#' costs, of which the mean-and-variance one allows for overdispersion.
#' @seealso \code{\link{cpt_assumptions}()}, \code{\link{cpt_sensitivity}()}
#'   for sweeping any argument.
#' @export
#' @family inference
#' @examples
#' set.seed(1)
#' x <- c(rnorm(100), rnorm(100, 2)) + as.numeric(arima.sim(list(ar = 0.6), 200))
#' cpt_robustness(x, method = "pelt")
cpt_robustness <- function(x, method = "pelt", over = "noise_model",
                           settings = NULL, margin = 5, seed = NULL, ...) {
  over <- cpt_match_arg(over, "noise_model", name = "over")
  validate_scalar(margin, "margin", min = 0)
  local_seed(seed)
  dots <- list(...)
  fit <- if (is_ggcpt(x)) x
  # A series whose `...` states the noise model is a fit under that model
  # against the others. The sweep used to write over a `change_in`, and to
  # run a `family` under every setting, where all of them were one model.
  stated <- is.null(fit) && is.null(settings) &&
    any(names(dots) %in%
          c("family", names(noise_model_settings()[[method]][[1]])))
  if (stated) {
    fit <- suppressWarnings(do.call(cpt_detect,
                                    c(list(x, method = method), dots)))
  }
  if (!is.null(fit)) {
    if (!bootstrap_possible(fit) || !rerun_matches_result(fit)) {
      cpt_abort("`cpt_robustness()` re-runs the detector, and this result ",
                "cannot be re-run from the object: ",
                not_rerunnable_because(fit) %||%
                  "its method is not one cpt_detect() knows", ".",
                class = "capability_absent")
    }
    method <- scalar_chr(fit$method)
    if (is.null(dots$penalty)) dots$penalty <- rerun_penalty(fit)
    # The fit's gaps and constraints hold under every noise model. Not
    # `min_effect`, a filter on mean shifts that the settings changing the
    # cost to mean-and-variance would refuse.
    cons <- rerun_constraints(fit)
    cons$min_effect <- NULL
    for (nm in setdiff(names(cons), names(dots))) dots[[nm]] <- cons[[nm]]
    dots <- replay_engine_args(fit, dots, "cpt_robustness()")
    label <- fit_setting(fit)
    if (!stated) label <- paste0("the fit (", label, ")")
    settings <- robustness_alternatives(fit, settings, dots, label)
    series <- wide_values(fit) %||% fit$data$value
  } else {
    series <- x
  }
  settings <- settings %||% noise_model_settings()[[method]]
  if (is.null(settings)) {
    have <- names(noise_model_settings())
    cpt_abort("`", method, "` has no noise-model argument to vary. Methods ",
              "that do: ", paste(have, collapse = ", "), ". To compare with ",
              "an engine that models autocorrelated noise, see ",
              "ggcpt_compare(x, methods = c(\"", method, "\", \"decafs\")).",
              class = "unsupported",
              data = list(method = method, requested = "noise_model",
                          supported = have))
  }
  if (!is.list(settings) || is.null(names(settings)) ||
      length(settings) < 2L) {
    cpt_abort("`settings` must be a named list of at least ",
              if (is.null(fit)) "two settings" else "one setting",
              ", each a list of cpt_detect() arguments.",
              class = "bad_argument")
  }
  fits <- lapply(seq_along(settings), function(i) {
    # A fit is its own reference. It used to be re-run under the first
    # setting of the sweep, so a variance fit with one changepoint was
    # reported against "31 reference changepoints" of a mean fit nobody had
    # asked for.
    if (i == 1L && !is.null(fit)) return(fit)
    st <- settings[[i]]
    args <- utils::modifyList(dots, st)
    tryCatch(suppressWarnings(do.call(cpt_detect,
                                      c(list(series, method = method), args))),
             error = function(e) e)
  })
  names(fits) <- names(settings)
  failed <- vapply(fits, inherits, logical(1), "error")
  if (failed[1]) {
    cpt_abort("The reference setting (", names(settings)[1], ") failed: ",
              conditionMessage(fits[[1]]), class = "engine_error",
              parent = fits[[1]])
  }
  if (any(failed)) {
    cpt_warn(sum(failed), " of ", length(failed), " settings failed; their ",
             "rows have `n_cp = NA` and the message in `error`. The first ",
             "was: ", conditionMessage(fits[failed][[1]]),
             class = "replicates_failed")
  }
  cps <- lapply(fits, function(f) if (inherits(f, "error")) integer(0) else
    f$changepoints$cp)
  n_cp <- lengths(cps)
  powered <- !failed & !(n_cp == 0L & n_cp[1] > 0L)
  # A setting that did not run found neither something nor nothing.
  n_cp[failed] <- NA_integer_
  powered[1] <- TRUE
  ref <- cps[[1]]
  alt <- which(powered)[-1]
  found_by <- vapply(ref, function(cp) {
    sum(vapply(alt, function(j) any(abs(cps[[j]] - cp) <= margin),
               logical(1)))
  }, numeric(1))
  all_cp <- sort(unique(unlist(cps[powered])))
  clusters <- if (length(all_cp)) {
    cluster_changepoints(stats::setNames(cps[powered],
                                         names(settings)[powered]), margin)
  } else {
    tibble::tibble(cp = integer(), votes = integer())
  }
  out <- list(
    method = method,
    settings = tibble::tibble(
      setting = names(settings), n_cp = unname(n_cp),
      powered = unname(powered),
      error = vapply(fits, function(f) if (inherits(f, "error"))
        conditionMessage(f) else NA_character_, character(1))),
    changepoints = tibble::tibble(
      cp = ref, found_by = as.integer(found_by), of = length(alt),
      survives = if (length(alt)) found_by == length(alt) else NA),
    union = nrow(clusters),
    intersection = sum(clusters$votes == sum(powered)),
    margin = margin,
    fits = fits[!failed]
  )
  idx <- fits[[1]]$index
  if (!is.null(idx)) {
    out$index <- idx
    out$changepoints <- tibble::add_column(out$changepoints,
                                           cp_index = idx[ref], .after = "cp")
  }
  structure(out, class = "ggcpt_robustness")
}

# Internal: the settings a finished fit is compared under: itself first, then
# the method's other noise models that ask the same question.
#' @noRd
robustness_alternatives <- function(fit, settings, dots, label) {
  own <- stats::setNames(list(list()), label)
  if (!is.null(settings)) {
    if (!is.list(settings) || is.null(names(settings))) return(settings)
    return(c(own, settings))
  }
  sweep <- noise_model_settings()[[scalar_chr(fit$method)]]
  if (is.null(sweep)) return(NULL)
  ci <- scalar_chr(fit$change_in)
  has_family <- !is.null(fit$family)
  keep <- vapply(sweep, function(st) {
    # The same setting as the fit's own is not an alternative to it...
    same <- all(vapply(names(st), function(a) {
      used <- if (a == "change_in") ci else {
        dots[[a]] %||% derived_args_for(scalar_chr(fit$method), ci,
                                        NULL)[[a]] %||% sweep[[1]][[a]]
      }
      identical(as.character(used), as.character(st[[a]]))
    }, logical(1)))
    # ...and changes in the mean are not what a variance fit looked for.
    other_question <- identical(ci, "var") &&
      any(unlist(st) %in% c("mean"))
    (!same || has_family) && !other_question
  }, logical(1))
  alt <- sweep[keep]
  if (has_family) {
    # The fit's family gives way to the setting's Gaussian cost.
    alt <- lapply(alt, function(st) c(st, list(family = NULL)))
    names(alt) <- paste0("Gaussian, ", names(alt))
  }
  c(own, alt)
}

# Internal: how a fit's own noise model reads, for the first row.
#' @noRd
fit_setting <- function(fit) {
  ea <- fit$engine_args
  arg <- setdiff(intersect(names(ea), names(noise_model_settings()[[
    scalar_chr(fit$method)]][[1]])), "change_in")
  if (!is.null(fit$family)) {
    paste0("family = \"", scalar_chr(fit$family), "\"")
  } else if (length(arg)) {
    paste0(arg[1], " = ", deparse(ea[[arg[1]]])[1])
  } else {
    paste0("change_in = \"", scalar_chr(fit$change_in), "\"")
  }
}

#' @rdname cpt_robustness
#' @param object A \code{ggcpt_robustness} object (for \code{autoplot()}).
#' @export
print.ggcpt_robustness <- function(x, ...) {
  cat("ggcpt_robustness (method: ", x$method, ", over the noise model)\n",
      sep = "")
  print(x$settings[, c("setting", "n_cp", "powered")])
  failed <- !is.na(x$settings$error)
  if (any(failed)) {
    cat("Settings that failed: ", sum(failed), " (see `$settings$error`)\n",
        sep = "")
  }
  if (any(!x$settings$powered & !failed)) {
    cat("Settings finding nothing where the reference finds changepoints ",
        "are left out of the count:\nthey have no power here, and are not ",
        "votes against.\n", sep = "")
  }
  cat("\nReference changepoints (", x$settings$setting[1], "):\n", sep = "")
  print(x$changepoints)
  cat("\nLocations found by any powered setting: ", x$union,
      "; by every one: ", x$intersection, ".\n", sep = "")
  gone <- x$changepoints$cp[x$changepoints$survives %in% FALSE]
  if (nrow(x$changepoints) && all(x$changepoints$of == 0L)) {
    cat("No other noise model had the power to say whether these hold.\n",
        sep = "")
  }
  if (length(gone)) {
    cat("Not found under every noise model: ", paste(gone, collapse = ", "),
        ". Treat these as the ones that depend on the noise assumption.\n",
        sep = "")
  }
  invisible(x)
}

# Internal note: the reference setting's changepoints and whether each
# survives, which is what print() leads with.
#' @rdname cpt_robustness
#' @export
tidy.ggcpt_robustness <- function(x, ...) {
  x$changepoints
}

#' @rdname cpt_robustness
#' @export
autoplot.ggcpt_robustness <- function(object, ...) {
  rows <- lapply(seq_along(object$fits), function(i) {
    f <- object$fits[[i]]
    tibble::tibble(setting = names(object$fits)[i], cp = f$changepoints$cp)
  })
  d <- do.call(rbind, rows)
  d$setting <- factor(d$setting, levels = rev(object$settings$setting))
  at <- function(cp) if (is.null(object$index)) cp else object$index[cp]
  d$x <- at(d$cp)
  ggplot2::ggplot(d, ggplot2::aes(x = x, y = setting)) +
    ggplot2::geom_vline(xintercept = at(object$changepoints$cp),
                        colour = "grey80") +
    ggplot2::geom_point(size = 2.5, colour = "#0072B2") +
    # A setting that found nothing keeps its row.
    ggplot2::scale_y_discrete(drop = FALSE) +
    ggplot2::labs(x = "Changepoint", y = NULL,
                  title = paste0("Changepoints under each noise model (",
                                 object$method, ")"),
                  subtitle = "Grey rules: the reference setting's changepoints") +
    theme_ggcpt()
}
