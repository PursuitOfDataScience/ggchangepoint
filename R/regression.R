# ---------------------------------------------------------------------------
# Regression breakpoints: the formula route of cpt_detect(), coefficients
# per segment, and the segment-model layer (cpt_segment_models(),
# predict()).
#
# The two regression engines are the package's two most downloaded, and
# until 0.6.0 the dispatcher could reach neither in its regression form:
# `cpt_detect(y ~ x, data = d, method = "strucchange")` died in
# as.numeric(), and segmented_wrapper() hard-coded a line in time, which
# throws away the point of an engine built to find breakpoints in the
# relationship between a response and a covariate. A breakpoint in a model
# is a change in its coefficients, so the result now carries them.
# ---------------------------------------------------------------------------

#' @noRd
detect_regression <- function(spec, method, change_in, penalty, family,
                              na_action, fixed, within, min_segment,
                              min_effect, keep_fit, user_call, ...) {
  dots <- list(...)
  fm <- formula_methods()
  if (!is.character(method) || length(method) != 1L || is.na(method)) {
    cpt_abort("`method` must be one method name.", class = "bad_argument")
  }
  if (!is.null(registry_get(method))) {
    cpt_abort("`", method, "` is a registered method, which is handed a ",
              "series. A formula with covariates needs one of ",
              paste(fm, collapse = ", "), "; for the response alone, write `",
              spec$response, " ~ 1`.", class = "unsupported",
              data = list(method = method, requested = "formula",
                          supported = fm))
  }
  builtin <- builtin_registry()$method
  method <- cpt_match_arg(method, builtin, class = "unknown_method",
                          hint = "Run `cpt_methods()` for the full list.")
  if (!method %in% fm) {
    cpt_abort("Method `", method, "` detects changes in a series, not in a ",
              "regression, so it cannot use the covariates in the formula. ",
              "With covariates use one of ", paste(fm, collapse = ", "),
              "; for the response alone, write `", spec$response, " ~ 1`.",
              class = "unsupported",
              data = list(method = method, requested = "formula",
                          supported = fm))
  }
  change_in <- cpt_match_arg(change_in, cpt_change_in_levels())
  if (!change_in %in% c("mean", "regression")) {
    cpt_abort("A formula with covariates detects a change in the ",
              "regression's coefficients: `change_in = \"regression\"` (the ",
              "default \"mean\" is read the same way), not \"", change_in,
              "\".", class = "unsupported",
              data = list(method = method, requested = change_in,
                          supported = "regression"))
  }
  if (!is.null(min_effect)) {
    cpt_abort("`min_effect` filters a shift in a mean; a regression result ",
              "reports changes in coefficients. Read them with `tidy(fit, ",
              "\"coefficients\")`.", class = "unsupported",
              data = list(method = method, requested = "min_effect",
                          supported = character(0)))
  }
  # `seed` as in cpt_detect(): scoped around the fit when the wrapper has
  # no argument of its own for it.
  wrapper <- builtin_registry()$wrapper[match(method, builtin)]
  if ("seed" %in% names(dots) &&
      !"seed" %in% names(formals(get(wrapper, asNamespace("ggchangepoint"))))) {
    seed_arg <- dots$seed
    dots$seed <- NULL
    local_seed(seed_arg)
  }
  fam <- resolve_family(method, "regression", family %||% "gaussian")
  given_args <- dots
  t0 <- proc.time()[["elapsed"]]

  # `segmented` fits the formula itself, offset included.
  if (method != "segmented") spec <- apply_offset(spec, fam$family, method)
  y <- spec$y
  X <- spec$X
  n <- length(y)
  if (any(is.infinite(y)) || any(is.infinite(X))) {
    cpt_abort("The response and covariates must be finite; ",
              sum(is.infinite(y)) + sum(is.infinite(X)),
              " infinite value(s) found.", class = "non_finite")
  }
  incomplete <- is.na(y) | !stats::complete.cases(X)
  na_info <- NULL
  if (any(incomplete)) {
    if (na_action == "error") {
      cpt_abort(sum(incomplete), " of ", n, " rows have a missing response ",
                "or covariate. Pass `na_action = \"omit\"` to drop them, ",
                "detect, and report locations in the original rows.",
                class = "non_finite",
                data = list(n_missing = sum(incomplete)))
    }
    if (na_action == "engine") check_engine_na(method, NULL)
    keep <- !incomplete
    na_info <- list(keep = keep, pos = which(keep), n = n, full = y)
    y <- y[keep]
    X <- X[keep, , drop = FALSE]
  }
  n_fit <- length(y)
  if (n_fit < max(3L, ncol(X) + 2L)) {
    cpt_abort("The regression has ", ncol(X), " coefficient(s) and ", n_fit,
              " complete row(s): too few to fit one segment, let alone ",
              "compare two.", class = "short_series",
              data = list(n = n_fit, method = method))
  }
  check_family_data(y, fam$family, method)

  if (method == "segmented") {
    if (!is.null(fixed) || !is.null(within) || !is.null(min_segment)) {
      cpt_abort("For `segmented` the breakpoint lives on the covariate's ",
                "scale, not in time, so `fixed`, `within` and `min_segment` ",
                "(positions) do not apply. Pass segmented's own `psi` ",
                "(starting values) or `fixed.psi` through `...`.",
                class = "unsupported",
                data = list(method = method,
                            requested = "fixed/within/min_segment",
                            supported = character(0)))
    }
    res <- do.call(segmented_wrapper,
                   c(list(spec$formula, data = spec$vars_data,
                          family = fam$family), dots))
    res$call <- record_call(user_call, "cpt_detect")
    res$regression$terms <- colnames(X)
    res$family <- fam$family
    res$runtime <- proc.time()[["elapsed"]] - t0
    res$engine_args <- record_engine_args(given_args, n)
    res <- attach_dependence(res)
    if (!is.null(na_info)) res$diagnostics$na_omitted <- list(
      positions = which(!na_info$keep), n_observed = length(na_info$pos))
    if (!keep_fit) res$fit <- NULL
    return(res)
  }

  keep_mask <- if (!is.null(na_info)) na_info$keep else NULL
  to_fit_positions <- function(p) {
    if (is.null(p) || is.null(keep_mask)) return(p)
    as.integer(pmax(1, pmin(to_compact_positions(p, keep_mask), n_fit - 1L)))
  }
  fixed_pos <- to_fit_positions(constraint_positions(fixed, spec$index, n,
                                                     "fixed"))
  windows <- within_windows(within, spec$index, n)
  if (!is.null(windows) && !is.null(keep_mask)) {
    windows <- compact_windows(windows, na_info$pos)
  }

  run_piece <- function(rows) {
    fit_regression_engine(method, y[rows], X[rows, , drop = FALSE], fam,
                          penalty, min_segment, dots)
  }
  if (!is.null(fixed_pos)) {
    parts <- detect_fixed(seq_len(n_fit), fixed_pos,
                          function(piece, rows) run_piece(rows),
                          min_len = max(3, 2 * (min_segment %||% 1)))
    cps <- parts$changepoints
    pieces <- parts$pieces
  } else {
    one <- run_piece(seq_len(n_fit))
    cps <- one$changepoints
    pieces <- list(one)
  }
  template <- run_template(pieces, method, "regression")
  res <- ggcpt_build(
    y, cps$cp, method = method, change_in = "regression",
    penalty = template$penalty, call = user_call,
    fit = if (is.null(fixed_pos)) pieces[[1]]$fit,
    extra_cp_cols = as.list(cps[, setdiff(names(cps), c("cp", "cp_value")),
                                drop = FALSE]))
  if (!is.null(fixed_pos)) {
    res$pieces <- pieces
    res$constraints <- list(fixed = fixed_pos)
  }
  if (!is.null(min_segment)) res$constraints$min_segment <- min_segment
  if (!is.null(windows)) {
    res$constraints$within <- windows
    res <- apply_within(res, windows)
  }
  res <- attach_regression(res, X, fam$family, spec)
  res$family <- fam$family
  res$runtime <- proc.time()[["elapsed"]] - t0
  res$engine_args <- record_engine_args(given_args, n)
  if (!is.null(na_info)) res <- restore_missing(res, na_info)
  res <- attach_index(res, spec$index, spec$index_label)
  res <- attach_dependence(res)
  warn_implausible_count(res)
  if (!keep_fit) res$fit <- NULL else warn_large_fit(res)
  res
}

# Internal: what the fit of a regression carries besides its changepoints:
# the design, each segment's coefficients and the fitted values. The
# wrappers' own results had none of it, only `change_in = "regression"`, and
# their effects, forecasts and segment models were those of the mean of the
# response.
#' @noRd
attach_regression <- function(res, X, family = "gaussian", spec = NULL) {
  if (is.null(colnames(X))) colnames(X) <- paste0("x", seq_len(ncol(X)))
  y <- res$data$value
  cps <- res$changepoints$cp
  res$coefficients <- segment_coefficients(y, X, cps, family)
  res$data$fitted <- piecewise_fitted(y, X, cps, family)
  res$regression <- list(
    formula = spec$formula, response = spec$response %||% "y",
    terms = colnames(X), family = family, X = X,
    variables = if (!is.null(spec)) formula_variables(spec, length(spec$y)))
  res
}

# Internal: a change in a regression whose covariates are not on the result
# (`hdreg`, `var`, a lasso, or one built with as_ggcpt()). What is left to
# describe is the mean of the response, which that change need not move.
#' @noRd
warn_no_design <- function(fit, what) {
  if (!identical(scalar_chr(fit$change_in), "regression") ||
      !is.null(fit$regression$X) || !is.null(fit$regression$formula)) {
    return(invisible(FALSE))
  }
  cpt_warn("This fit detected a change in the coefficients of a regression, ",
           "and its covariates are not stored on it, so ", what, ", which ",
           "the change found need not move.", class = "assumption",
           data = list(change_in = "regression"))
  invisible(TRUE)
}

# Internal: a regression as the request that makes it again: the formula and
# the data the result stores, or the covariates of a wrapper that was given
# them as a matrix. NULL where the result holds neither (`hdreg`, a lasso, a
# fit saved by 0.7.0).
#' @noRd
regression_request <- function(object) {
  reg <- object$regression
  if ("covariates" %in% attr(object$engine_args, "per_observation")) {
    if (is.null(reg$X)) return(NULL)
    n <- nrow(object$data)
    X <- matrix(NA_real_, n, ncol(reg$X), dimnames = list(NULL, reg$terms))
    X[object$na_map %||% seq_len(n), ] <- reg$X
    return(list(covariates = X))
  }
  if (!scalar_chr(object$method) %in% formula_methods() ||
      (is.null(reg$formula) && is.null(reg$X))) {
    return(NULL)
  }
  list(formula = if (is.null(reg$formula)) design_formula(reg$X) else
    segment_formula(reg, attr(object$fit, "ggcpt_base")),
    data = segment_model_frame(object))
}

# Internal: the untransformed variables the formula's right-hand side names,
# one row per observation, so a segment model can be the formula itself.
# The design matrix alone holds `log(z)` and the dummy columns of a factor,
# on which `.y ~ log(z)` or `.y ~ z + f` cannot be evaluated: every segment
# model of such a fit failed and was silently NULL.
#' @noRd
formula_variables <- function(spec, n) {
  out <- row_variables(spec$formula, spec$vars_data, n,
                       all.vars(spec$formula[[3]]))
  if (length(out)) out
}

# Internal: the model matrix as a data frame an engine's formula can read,
# with syntactic names and the response last, plus the formula
# `.y ~ . - 1` (the intercept, if any, is a column of the matrix).
#' @noRd
design_frame <- function(y, X) {
  nm <- make.names(colnames(X), unique = TRUE)
  nm[nm == ".y"] <- ".y.1"
  data <- as.data.frame(X, optional = TRUE)
  names(data) <- nm
  data$.y <- y
  list(data = data, formula = stats::as.formula(".y ~ . - 1"),
       names = stats::setNames(colnames(X), nm))
}

#' @noRd
fit_regression_engine <- function(method, y, X, fam, penalty, min_segment,
                                  dots) {
  if (method == "strucchange") {
    df <- design_frame(y, X)
    h <- if (!is.null(min_segment)) as.integer(min_segment) else
      dots$h %||% 0.15
    args <- c(list(df$formula, data = df$data, h = h),
              dots[setdiff(names(dots), "h")])
    return(do.call(strucchange_wrapper, args))
  }
  # fastcpd: its own penalty `beta`, translated as for a series.
  args <- list(y, family = fam$args$family, covariates = X)
  if (is.numeric(penalty)) {
    args$beta <- as.numeric(penalty)[1]
  } else if (is.character(penalty) && length(penalty) == 1L &&
             toupper(penalty) %in% c("MBIC", "BIC", "SIC", "MDL")) {
    args$beta <- if (identical(toupper(penalty), "SIC")) "BIC" else
      toupper(penalty)
  }
  args <- utils::modifyList(args, dots)
  if (!is.null(min_segment)) {
    cpt_abort("Method `fastcpd` has no minimum-segment argument, so ",
              "`min_segment` cannot be passed to it.", class = "unsupported")
  }
  do.call(fastcpd_wrapper, args)
}

# Internal: coefficients per segment, refitted by least squares (or by
# maximum likelihood for a Poisson or binomial family) on each segment's
# rows, with standard errors and Wald intervals. A coefficient the segment
# cannot identify (a covariate constant within it, or more coefficients
# than rows) is NA rather than an error.
#' @noRd
segment_coefficients <- function(y, X, cps, family = "gaussian",
                                 conf_level = 0.95) {
  bounds <- c(0L, sort(cps), length(y))
  z_crit <- stats::qnorm(1 - (1 - conf_level) / 2)
  out <- lapply(seq_len(length(bounds) - 1L), function(s) {
    rows <- (bounds[s] + 1L):bounds[s + 1L]
    ys <- y[rows]
    Xs <- X[rows, , drop = FALSE]
    ok <- !is.na(ys) & stats::complete.cases(Xs)
    ys <- ys[ok]
    Xs <- Xs[ok, , drop = FALSE]
    terms <- colnames(X)
    est <- se <- rep(NA_real_, length(terms))
    crit <- z_crit
    if (length(ys) > 0L) {
      fit <- tryCatch(suppressWarnings(
        if (identical(family, "gaussian") || is.null(family)) {
          stats::lm.fit(Xs, ys)
        } else {
          stats::glm.fit(Xs, ys, family = switch(family,
            poisson = stats::poisson(), binomial = stats::binomial(),
            stats::gaussian()))
        }), error = function(e) NULL)
      if (!is.null(fit)) {
        est <- unname(fit$coefficients)
        p <- fit$rank
        piv <- fit$qr$pivot[seq_len(p)]
        R <- fit$qr$qr[seq_len(p), seq_len(p), drop = FALSE]
        R[lower.tri(R)] <- 0
        inv <- tryCatch(chol2inv(R), error = function(e) NULL)
        if (!is.null(inv)) {
          if (identical(family, "gaussian") || is.null(family)) {
            df_res <- length(ys) - p
            if (df_res > 0) {
              sigma2 <- sum(fit$residuals^2) / df_res
              se[piv] <- sqrt(diag(inv) * sigma2)
              crit <- stats::qt(1 - (1 - conf_level) / 2, df_res)
            }
          } else {
            # glm.fit's qr is of the weighted matrix, so its inverse is the
            # covariance with the dispersion fixed at 1.
            se[piv] <- sqrt(diag(inv))
          }
        }
        est[!is.finite(est)] <- NA_real_
      }
    }
    tibble::tibble(segment = s, start = bounds[s] + 1L, end = bounds[s + 1L],
                   term = terms, estimate = est, std_error = se,
                   conf_low = est - crit * se, conf_high = est + crit * se)
  })
  do.call(rbind, out)
}

# Internal: the piecewise model's fitted values, on the response scale.
#' @noRd
piecewise_fitted <- function(y, X, cps, family = "gaussian") {
  coefs <- segment_coefficients(y, X, cps, family)
  bounds <- c(0L, sort(cps), length(y))
  out <- rep(NA_real_, length(y))
  for (s in seq_len(length(bounds) - 1L)) {
    rows <- (bounds[s] + 1L):bounds[s + 1L]
    b <- coefs$estimate[coefs$segment == s]
    b[is.na(b)] <- 0
    eta <- as.numeric(X[rows, , drop = FALSE] %*% b)
    out[rows] <- switch(family %||% "gaussian",
      poisson = exp(eta),
      binomial = stats::plogis(eta),
      eta)
  }
  out
}

# Internal: the design a series fit implies for its segment coefficients:
# an intercept (the segment level) for a change in mean, and a line in time
# for a change in slope.
#' @noRd
implied_design <- function(object) {
  n <- nrow(object$data)
  if (identical(scalar_chr(object$change_in), "slope")) {
    X <- cbind(`(Intercept)` = 1, time = seq_len(n))
  } else {
    X <- matrix(1, nrow = n, ncol = 1, dimnames = list(NULL, "(Intercept)"))
  }
  X
}

# Internal: tidy(fit, "coefficients").
#' @noRd
tidy_coefficients <- function(x, conf_level = 0.95) {
  if (!is.null(x$coefficients) && is.null(x$regression$X)) {
    if (identical(conf_level, 0.95)) return(x$coefficients)
    # A broken line is continuous, so its table cannot be rebuilt by fitting
    # each segment on its own, which is what the routes below do: asking for
    # a 90% interval used to change the estimates.
    if (inherits(x$fit, "segmented")) {
      var <- x$regression$seg_z %||% ".t"
      label <- if (is.null(x$regression$seg_z)) c(.t = "time") else
        stats::setNames(var, var)
      return(segmented_coefficients(x$fit, var, label, x$changepoints$cp,
                                    nrow(x$data), conf_level))
    }
    if (identical(scalar_chr(x$method), "segmented")) {
      cpt_abort("The interval for a broken line at another level needs the ",
                "engine's fit, and this result was made with `keep_fit = ",
                "FALSE`. The stored table is at 0.95.",
                class = "capability_absent",
                data = list(method = "segmented"))
    }
  }
  if (!is.null(x$regression$X)) {
    y <- x$data$value
    X <- x$regression$X
    if (!is.null(x$na_map)) y <- y[x$na_map]
    cps <- x$changepoints$cp
    if (!is.null(x$na_map)) cps <- match(cps, x$na_map)
    out <- segment_coefficients(y, X, cps, x$regression$family, conf_level)
    if (!is.null(x$na_map)) {
      out$start <- map_segment_start(out$start, x$na_map)
      out$end <- map_segment_end(out$end, x$na_map, nrow(x$data))
    }
    return(out)
  }
  if (n_coordinates(x) > 1L) {
    w <- x$data_wide
    cols <- setdiff(names(w), c("index", "index_value"))
    out <- lapply(cols, function(cl) {
      tb <- segment_coefficients(w[[cl]], implied_design(x),
                                 x$changepoints$cp,
                                 x$family %||% "gaussian", conf_level)
      tibble::add_column(tb, coordinate = cl, .before = 1)
    })
    return(do.call(rbind, out))
  }
  warn_no_design(x, "the coefficients are the segments' means")
  fam <- x$family %||% "gaussian"
  if (!fam %in% c("gaussian", "poisson", "binomial")) fam <- "gaussian"
  segment_coefficients(x$data$value, implied_design(x), x$changepoints$cp,
                       fam, conf_level)
}

#' Fit a model to every segment of a segmentation
#'
#' Detection says where the regimes change; this fits \emph{your} model to
#' each regime. Every segment of \code{fit} gets its own copy of
#' \code{model}, fitted by \code{engine} to that segment's rows, and the
#' result is a table with one fitted model per segment that
#' \code{tidy()}, \code{glance()} and \code{predict()} read.
#'
#' @param fit A \code{ggcpt} object.
#' @param model A formula. For a result from a formula fit it defaults to
#'   that formula; for a series it defaults to \code{value ~ 1} (the
#'   segment level), or \code{value ~ time} for a change in slope. The
#'   series is available as \code{value} (and as \code{.y}), its position as
#'   \code{time}, and the time index (when the result carries one) as
#'   \code{index}. A covariate of yours with one of those names is used
#'   instead of ours.
#' @param data Optional data frame with one row per observation, supplying
#'   covariates the model uses. For a formula fit the covariates are taken
#'   from the result.
#' @param engine The fitting function, called as \code{engine(model, data =
#'   segment_rows, ...)}. By default the model the detection itself used:
#'   \code{stats::lm} for a Gaussian fit, and \code{stats::glm} with the
#'   fit's family for \code{family = "poisson"}, \code{"binomial"},
#'   \code{"exponential"} and \code{"gamma"}.
#' @param coordinate For a multivariate result, the coordinate (a column name
#'   or number) to model. Required there: a segment model describes one
#'   series.
#' @param ... Further arguments for \code{engine}.
#' @return A \code{ggcpt_segment_models} tibble with one row per segment:
#'   \code{segment}, \code{start}, \code{end}, \code{n} and \code{model} (a
#'   list-column of fitted models, \code{NULL} where the fit failed).
#'   \code{tidy()} gives the coefficient table with a \code{segment}
#'   column; \code{glance()} one row per segment with \code{n},
#'   \code{sigma}, \code{r_squared}, \code{AIC}, \code{BIC} and
#'   \code{logLik}.
#' @seealso \code{\link{predict.ggcpt}()} to forecast from a segment,
#'   \code{\link{tidy.ggcpt}(what = "coefficients")} for the coefficients
#'   the detection itself implies.
#' @export
#' @family segment models
#' @examplesIf requireNamespace("strucchange", quietly = TRUE)
#' set.seed(1)
#' d <- data.frame(x = runif(200))
#' d$y <- ifelse(seq_len(200) <= 100, 1 + 2 * d$x, 3 - d$x) + rnorm(200, 0, 0.3)
#' fit <- cpt_detect(y ~ x, data = d, method = "strucchange")
#' sm <- cpt_segment_models(fit)
#' tidy(sm)
#' glance(sm)
cpt_segment_models <- function(fit, model = NULL, data = NULL,
                               engine = NULL, ..., coordinate = NULL) {
  if (!is_ggcpt(fit)) {
    cpt_abort("`fit` must be a ggcpt object.", class = "bad_argument")
  }
  fit <- one_coordinate(fit, coordinate, "cpt_segment_models()")
  engine <- engine %||% family_engine(fit$family)
  if (!is.function(engine)) {
    cpt_abort("`engine` must be a model-fitting function such as stats::lm.",
              class = "bad_argument")
  }
  frame <- segment_model_frame(fit, data)
  if (is.null(model)) {
    model <- if (!is.null(fit$regression$formula)) {
      segment_formula(fit$regression, attr(fit$fit, "ggcpt_base"))
    } else if (!is.null(fit$regression$X)) {
      # Made from a matrix of covariates, or imported with a formula that was
      # not read back.
      design_formula(fit$regression$X)
    } else if (identical(scalar_chr(fit$change_in), "slope")) {
      value ~ time
    } else {
      warn_no_design(fit, paste0("each segment's model is its mean (`value ",
                                 "~ 1`; give `model` and `data` for yours)"))
      value ~ 1
    }
  }
  if (!inherits(model, "formula")) {
    cpt_abort("`model` must be a formula.", class = "bad_argument")
  }
  seg <- fit$segments
  models <- lapply(seq_len(nrow(seg)), function(s) {
    rows <- seg$start[s]:seg$end[s]
    tryCatch(engine(model, data = frame[rows, , drop = FALSE], ...),
             error = function(e) NULL)
  })
  out <- tibble::tibble(segment = seg$seg_id, start = seg$start,
                        end = seg$end, n = seg$n, model = models)
  structure(out, class = c("ggcpt_segment_models", class(out)),
            formula = model, method = scalar_chr(fit$method),
            family = fit$family, own_time = !isTRUE(attr(frame, "user_time")),
            columns = names(frame))
}

# Internal: the engine that fits the model the detection used. Least squares
# on a count or a waiting time gave a prediction interval of -0.87 to 1.47
# for a count.
#' @noRd
family_engine <- function(family) {
  glm_with <- function(fam) {
    function(formula, data, ...) {
      stats::glm(formula, data = data, family = fam, ...)
    }
  }
  switch(scalar_chr(family %||% "gaussian"),
         poisson = glm_with(stats::poisson()),
         binomial = glm_with(stats::binomial()),
         exponential = , gamma = glm_with(stats::Gamma(link = "log")),
         stats::lm)
}

# Internal: the formula of a regression fit, for a segment model. The
# response on the result already has the offset taken out (see
# apply_offset()), except for `segmented`, which fits the formula itself.
#' @noRd
segment_formula <- function(regression, base = NULL) {
  f <- regression$formula
  # Fits made before 0.9.0 keep a `.` as it was written.
  if ("." %in% all.vars(f)) {
    if (!is.null(regression$X)) return(design_formula(regression$X))
    if (inherits(base, "lm")) f <- stats::formula(base)
  }
  out <- if (is.null(regression$seg_z)) {
    tt <- stats::terms(f, data = regression$variables)
    if (is.null(attr(tt, "offset"))) {
      stats::as.formula(paste0(".y ~ ", paste(deparse(f[[3]]),
                                              collapse = "")))
    } else {
      stats::reformulate(attr(tt, "term.labels"), response = ".y",
                         intercept = attr(tt, "intercept") == 1L)
    }
  } else {
    stats::as.formula(paste0(".y ~ ", paste(deparse(f[[3]]), collapse = "")))
  }
  environment(out) <- environment(f) %||% globalenv()
  out
}

# Internal: the same model written on the columns of its design matrix.
#' @noRd
design_formula <- function(X) {
  cols <- setdiff(colnames(X), "(Intercept)")
  out <- stats::reformulate(if (length(cols)) paste0("`", cols, "`") else "1",
                            response = ".y",
                            intercept = "(Intercept)" %in% colnames(X))
  environment(out) <- globalenv()
  out
}

# Internal: a multivariate result as one of its coordinates, or a refusal
# that names them. cpt_segment_models() and predict() used the first
# coordinate and did not say so.
#' @noRd
one_coordinate <- function(fit, coordinate, what) {
  wide <- fit$data_wide
  if (n_coordinates(fit) <= 1L) {
    if (!is.null(coordinate)) {
      cpt_abort("`coordinate` chooses one series of a multivariate result, ",
                "and this one has a single series.", class = "bad_argument")
    }
    return(fit)
  }
  cols <- setdiff(names(wide), c("index", "index_value"))
  if (is.null(coordinate)) {
    cpt_abort("`", what, "` describes one series, and this `",
              scalar_chr(fit$method), "` result has ", length(cols),
              ". Name one with `coordinate = ` (",
              paste(utils::head(cols, 6), collapse = ", "),
              if (length(cols) > 6L) ", ..." else "", ").",
              class = "wrong_dimension",
              data = list(coordinates = cols))
  }
  if (is.numeric(coordinate) && length(coordinate) == 1L &&
      coordinate %in% seq_along(cols)) {
    coordinate <- cols[coordinate]
  }
  if (!is.character(coordinate) || length(coordinate) != 1L ||
      !coordinate %in% cols) {
    cpt_abort("`coordinate` must be one of the result's coordinates: ",
              paste(utils::head(cols, 10), collapse = ", "), ".",
              class = "bad_argument")
  }
  fit$data$value <- wide[[coordinate]]
  fit$data_wide <- NULL
  fit$segments <- build_segments(fit$data$value, fit$changepoints$cp)
  if (nrow(fit$changepoints)) {
    fit$changepoints$cp_value <- fit$data$value[fit$changepoints$cp]
  }
  fit
}

# Internal: the data a segment model is fitted on: the series, its
# position and index, the covariates of a formula fit, and any `data`.
#' @noRd
segment_model_frame <- function(fit, data = NULL) {
  n <- nrow(fit$data)
  # The user's own variables first. `value`, `time` and `index` are names
  # this function offers for the series, its position and its index, and a
  # covariate may well be called one of them: `y ~ value` was fitted with
  # the response as its own covariate (slope exactly 1), and `y ~ time` with
  # the row number.
  frame <- data.frame(.y = fit$data$value)
  add <- function(tab) {
    new <- setdiff(names(tab), names(frame))
    if (length(new)) frame <<- cbind(frame, tab[, new, drop = FALSE])
  }
  if (!is.null(fit$regression)) {
    vars <- fit$regression$variables
    if (is.data.frame(vars) && nrow(vars) == n) add(vars)
    if (!is.null(fit$regression$X)) {
      X <- fit$regression$X
      full <- matrix(NA_real_, nrow = n, ncol = ncol(X),
                     dimnames = list(NULL, colnames(X)))
      rows <- fit$na_map %||% seq_len(n)
      full[rows, ] <- X
      covs <- as.data.frame(full, optional = TRUE)
      names(covs) <- colnames(X)
      add(covs[, setdiff(names(covs), "(Intercept)"), drop = FALSE])
    } else if (!is.null(fit$fit$model) && nrow(fit$fit$model) == n) {
      add(as.data.frame(fit$fit$model, optional = TRUE))
    }
  }
  if (!is.null(data)) {
    if (!is.data.frame(data) || nrow(data) != n) {
      cpt_abort("`data` must be a data frame with one row per observation ",
                "(", n, "); got ", if (is.data.frame(data)) nrow(data) else
                  class(data)[1], ".", class = "bad_argument")
    }
    data <- as.data.frame(data)
    if ("value" %in% names(data) && is.null(fit$regression) &&
        !isTRUE(all.equal(as.numeric(data$value),
                          as.numeric(fit$data$value)))) {
      cpt_abort("`data` has a column called `value`, which is the name this ",
                "function gives the series itself, and the two differ. ",
                "Rename the column, or write the model on `.y`.",
                class = "bad_argument")
    }
    add(data)
  }
  user_time <- "time" %in% names(frame)
  add(data.frame(value = fit$data$value, time = seq_len(n)))
  if (!is.null(fit$index) && !"index" %in% names(frame)) {
    frame$index <- fit$index
  }
  attr(frame, "user_time") <- user_time
  frame
}

#' @rdname cpt_segment_models
#' @param x A \code{ggcpt_segment_models} object.
#' @param conf_level Confidence level for the coefficient intervals.
#' @export
tidy.ggcpt_segment_models <- function(x, conf_level = 0.95, ...) {
  rows <- lapply(seq_len(nrow(x)), function(i) {
    m <- x$model[[i]]
    if (is.null(m)) return(NULL)
    tab <- tryCatch(stats::coef(summary(m)), error = function(e) NULL)
    if (is.null(tab) || !nrow(tab)) return(NULL)
    stat_col <- if (ncol(tab) >= 4L) tab[, 4] else NA_real_
    df_res <- tryCatch(stats::df.residual(m), error = function(e) Inf)
    crit <- if (inherits(m, "glm") || !is.finite(df_res)) {
      stats::qnorm(1 - (1 - conf_level) / 2)
    } else {
      stats::qt(1 - (1 - conf_level) / 2, df_res)
    }
    tibble::tibble(segment = x$segment[i], term = rownames(tab),
                   estimate = tab[, 1], std_error = tab[, 2],
                   statistic = tab[, 3], p_value = stat_col,
                   conf_low = tab[, 1] - crit * tab[, 2],
                   conf_high = tab[, 1] + crit * tab[, 2])
  })
  out <- do.call(rbind, rows)
  out %||% tibble::tibble(segment = integer(), term = character(),
                          estimate = numeric(), std_error = numeric(),
                          statistic = numeric(), p_value = numeric(),
                          conf_low = numeric(), conf_high = numeric())
}

#' @rdname cpt_segment_models
#' @export
glance.ggcpt_segment_models <- function(x, ...) {
  num <- function(f) vapply(x$model, function(m) {
    if (is.null(m)) return(NA_real_)
    v <- tryCatch(suppressWarnings(as.numeric(f(m))[1]),
                  error = function(e) NA_real_)
    if (length(v) != 1L) NA_real_ else v
  }, numeric(1))
  tibble::tibble(
    segment = x$segment, n = x$n,
    sigma = num(stats::sigma),
    r_squared = num(function(m) {
      s <- summary(m)
      if (is.null(s$r.squared)) NA_real_ else s$r.squared
    }),
    AIC = num(stats::AIC), BIC = num(stats::BIC),
    logLik = num(stats::logLik)
  )
}

#' @rdname cpt_segment_models
#' @export
print.ggcpt_segment_models <- function(x, ...) {
  cat("ggcpt_segment_models (", nrow(x), " segments, model: ",
      paste(deparse(attr(x, "formula")), collapse = ""), ")\n", sep = "")
  ok <- !vapply(x$model, is.null, logical(1))
  print(tibble::tibble(segment = x$segment, start = x$start, end = x$end,
                       n = x$n, fitted = ok))
  invisible(x)
}

#' Forecast from a segment of a segmentation
#'
#' The point of detecting a regime change is usually that the earlier
#' regime should no longer inform what happens next. \code{predict()} on a
#' \code{ggcpt} forecasts from one segment only (by default the last), with
#' the segment's own model.
#'
#' @param object A \code{ggcpt} object.
#' @param newdata Optional data frame of covariates (for a formula fit, or a
#'   segment model with covariates), or of \code{time} positions.
#' @param h Forecast horizon, when \code{newdata} is not given: the
#'   positions \code{n + 1} to \code{n + h}. Defaults to \code{1}.
#' @param segment Which segment to forecast from: \code{"last"} (the
#'   default) or a segment number.
#' @param models Optional \code{\link{cpt_segment_models}()} result; built
#'   with its defaults when omitted.
#' @param level Level of the prediction interval. Defaults to \code{0.95}.
#' @param ... Further arguments for the model's \code{predict()} method.
#' @return A tibble with \code{time} (when forecasting by horizon),
#'   \code{.pred}, and \code{.lower}/\code{.upper} when a prediction
#'   interval exists: from the model for a Gaussian segment, from the
#'   negative binomial predictive distribution for counts, and from the F
#'   distribution for waiting times. Both of the latter carry the
#'   uncertainty of the estimated rate. A binary outcome has a predicted
#'   probability and no interval.
#' @export
#' @family segment models
#' @examples
#' set.seed(1)
#' fit <- cpt_detect(c(rnorm(100), rnorm(100, 3)), method = "pelt")
#' predict(fit, h = 3)
predict.ggcpt <- function(object, newdata = NULL, h = 1, segment = "last",
                          models = NULL, level = 0.95, ...) {
  validate_scalar(level, "level", min = 0, max = 1, min_open = TRUE,
                  max_open = TRUE)
  if (is.null(models) && n_coordinates(object) > 1L) {
    cpt_abort("A forecast is for one series, and this result has ",
              n_coordinates(object), ". Pass `models = ",
              "cpt_segment_models(fit, coordinate = ...)` for the one to ",
              "forecast.", class = "wrong_dimension")
  }
  models <- models %||% cpt_segment_models(object)
  if (!inherits(models, "ggcpt_segment_models")) {
    cpt_abort("`models` must come from cpt_segment_models().",
              class = "bad_argument")
  }
  s <- if (identical(segment, "last")) nrow(models) else {
    validate_scalar(segment, "segment", min = 1, max = nrow(models))
    as.integer(segment)
  }
  m <- models$model[[s]]
  if (is.null(m)) {
    cpt_abort("The model for segment ", s, " could not be fitted, so there ",
              "is nothing to forecast from.", class = "engine_error")
  }
  n <- nrow(object$data)
  by_horizon <- is.null(newdata)
  # The variables a forecast has to be given. Another name in the formula is
  # a constant (the knots of a spline) and the formula holds it.
  uses <- tryCatch(all.vars(stats::delete.response(stats::terms(m))),
                   error = function(e) character(0))
  uses <- intersect(uses, attr(models, "columns") %||% uses)
  if (!by_horizon) {
    # A variable missing here was looked up in the session: a forecast from
    # `time` without that column failed with "object is not a matrix", having
    # found the function of that name.
    absent <- setdiff(uses, names(newdata))
    if (length(absent)) {
      cpt_abort("`newdata` has no column ",
                paste0("`", absent, "`", collapse = " or "), ", which the ",
                "model for segment ", s, " uses",
                if ("time" %in% absent && !isFALSE(attr(models, "own_time"))) {
                  " (`time` is the position in the series)"
                }, ".", class = "bad_argument",
                data = list(variables = absent))
    }
  } else {
    validate_scalar(h, "h", min = 1)
    # A horizon supplies future positions only. A model on covariates needs
    # their future values, and asking for a horizon without them reached
    # the model's own predict() as "object 'z' not found".
    missing_vars <- if (isFALSE(attr(models, "own_time"))) uses else
      setdiff(uses, "time")
    if (length(missing_vars)) {
      cpt_abort("The model for segment ", s, " uses ",
                paste0("`", missing_vars, "`", collapse = ", "), ", so a ",
                "forecast needs ", if (length(missing_vars) == 1L) "its" else
                  "their", " future values: pass them as `newdata` (one row ",
                "per step) instead of `h`.", class = "bad_argument",
                data = list(variables = missing_vars))
    }
    newdata <- data.frame(time = n + seq_len(as.integer(h)))
  }
  pred <- if (!inherits(m, "glm")) tryCatch(
    stats::predict(m, newdata = newdata, interval = "prediction",
                   level = level, ...),
    error = function(e) NULL)
  out <- if (inherits(m, "glm")) {
    predict_family(m, newdata, attr(models, "family"), level, s)
  } else if (is.matrix(pred)) {
    tibble::tibble(.pred = unname(pred[, "fit"]),
                   .lower = unname(pred[, "lwr"]),
                   .upper = unname(pred[, "upr"]))
  } else {
    p <- tryCatch(
      stats::predict(m, newdata = newdata, type = "response", ...),
      error = function(e) {
        cpt_abort("Could not forecast from the model for segment ", s, ": ",
                  conditionMessage(e), class = "bad_argument", parent = e)
      })
    tibble::tibble(.pred = unname(as.numeric(p)))
  }
  if (by_horizon) out <- tibble::add_column(out, time = newdata$time,
                                            .before = 1)
  attr(out, "segment") <- s
  out
}

# Internal: a forecast from a segment's generalised linear model, on the
# response scale, with a predictive interval for one new observation. The
# estimated rate is given a gamma distribution with the mean and variance
# the fit reports, which makes the predictive distribution of a count
# negative binomial, and that of a waiting time (relative to its mean) F.
#' @noRd
predict_family <- function(m, newdata, family, level, s) {
  p <- tryCatch(
    suppressWarnings(stats::predict(m, newdata = newdata, type = "response",
                                    se.fit = TRUE)),
    error = function(e) {
      cpt_abort("Could not forecast from the model for segment ", s, ": ",
                conditionMessage(e), class = "bad_argument", parent = e)
    })
  mu <- unname(as.numeric(p$fit))
  se <- unname(as.numeric(p$se.fit))
  out <- tibble::tibble(.pred = mu)
  a <- c((1 - level) / 2, (1 + level) / 2)
  fam <- scalar_chr(family %||% m$family$family)
  if (identical(fam, "poisson")) {
    size <- pmin(mu^2 / pmax(se^2, 1e-300), 1e8)
    out$.lower <- stats::qnbinom(a[1], size = size, mu = mu)
    out$.upper <- stats::qnbinom(a[2], size = size, mu = mu)
  } else if (fam %in% c("exponential", "gamma")) {
    shape <- if (identical(fam, "exponential")) 1 else
      1 / summary(m)$dispersion
    df2 <- 2 * shape * length(m$y)
    out$.lower <- mu * stats::qf(a[1], 2 * shape, df2)
    out$.upper <- mu * stats::qf(a[2], 2 * shape, df2)
  }
  out
}
