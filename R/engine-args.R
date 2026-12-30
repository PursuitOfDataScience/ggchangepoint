# ---------------------------------------------------------------------------
# What an engine was given beyond the series.
#
# A result recorded its method, change type, penalty, family and
# constraints, and not the engine's own arguments. The tools that re-run a
# fit therefore re-ran a different one: `cpt_detect(x, "pelt", minseglen =
# 100)` found nothing, and cpt_influence() reported that deleting any
# observation added two changepoints, because the re-runs had lost
# `minseglen`. The arguments are now recorded on the result as
# `$engine_args` and replayed by every tool that re-runs it.
# ---------------------------------------------------------------------------

# Internal: arguments that hold one value, or one row, per observation. They
# have to follow the series when observations are dropped or split, and they
# are too large (and too particular to this series) to be replayed on
# another one, so a result records their names only.
#' @noRd
per_observation_args <- function() {
  c("response", "covariates", "copy2", "weights", "w", "sd")
}

#' @noRd
is_per_observation <- function(name, value, n) {
  name %in% per_observation_args() && length(value) > 1L &&
    NROW(value) == n
}

# Internal: keep the per-observation arguments in step with the series when
# only `rows` of its `n` observations are handed to the engine
# (`na_action = "omit"`, and each stretch between `fixed` changepoints).
#' @noRd
subset_observation_args <- function(args, rows, n) {
  for (nm in names(args)) {
    v <- args[[nm]]
    if (!nzchar(nm) || !is_per_observation(nm, v, n)) next
    args[[nm]] <- if (is.matrix(v) || is.data.frame(v)) {
      v[rows, , drop = FALSE]
    } else {
      v[rows]
    }
  }
  args
}

# Internal: the engine arguments cpt_detect() derives from `change_in`, for a
# method and a request. They are part of the record because the label on a
# result does not always give them back: a `cpm` fit asked for `change_in =
# "mean"` runs a Mann-Whitney test and is labelled "distribution", and a
# re-run that asked for "distribution" ran a Kolmogorov-Smirnov one.
#' @noRd
request_args <- function(method, change_in) {
  names_by_request <- c(not = "contrast", idetect = "contrast",
                        cpm = "cpm_type", kcp = "running_stat",
                        sn = "parameter", fastcpd = "family",
                        gfpop = "family")
  nm <- unname(names_by_request[method])
  if (is.na(nm)) return(list())
  derived_args_for(method, change_in, NULL)[nm]
}

# Internal: the record a result keeps. `NULL` when nothing was passed. The
# names of per-observation arguments, and of arguments whose value could not
# be recovered, travel as attributes.
#' @noRd
record_engine_args <- function(args, n, not_recovered = character(0)) {
  nms <- names(args) %||% rep("", length(args))
  args <- args[nzchar(nms)]
  args <- args[!vapply(args, is.null, logical(1))]
  per_obs <- vapply(names(args), function(nm) {
    is_per_observation(nm, args[[nm]], n)
  }, logical(1))
  out <- args[!per_obs]
  if (!length(out) && !any(per_obs) && !length(not_recovered)) return(NULL)
  if (any(per_obs)) attr(out, "per_observation") <- names(args)[per_obs]
  if (length(not_recovered)) attr(out, "not_recovered") <- not_recovered
  out
}

# Internal: the same record for a wrapper called directly. The call holds
# the literals; what it holds as a variable is read from the wrapper's own
# frame, where a formal has at most been normalised by then (a match.arg()
# choice, a default filled in).
#' @noRd
wrapper_engine_args <- function(call, frame, method, n) {
  fun <- called_function(call)
  reg <- builtin_registry_core()
  i <- match(method, reg$method)
  if (is.na(fun) || is.na(i) || !identical(fun, reg$wrapper[i])) return(NULL)
  a <- as.list(call)[-1]
  nms <- names(a) %||% rep("", length(a))
  formal <- names(formals(get(fun, envir = asNamespace("ggchangepoint"))))
  skip <- c("", formal[1], "data", "change_in", "penalty", "cp_method")
  dots <- NULL
  out <- list()
  lost <- character(0)
  for (nm in setdiff(nms, skip)) {
    v <- a[[nm]]
    if (!is.name(v) && !is.call(v)) {
      if (!is.null(v)) out[[nm]] <- v
      next
    }
    val <- tryCatch({
      if (nm %in% formal) {
        list(get(nm, envir = frame, inherits = FALSE))
      } else {
        if (is.null(dots)) dots <- eval(quote(list(...)), frame)
        if (nm %in% names(dots)) list(dots[[nm]]) else NULL
      }
    }, error = function(e) NULL)
    if (is.null(val)) {
      lost <- c(lost, nm)
    } else if (!is.null(val[[1]])) {
      out[[nm]] <- val[[1]]
    }
  }
  # What the method name decides (`test = "snht"`) is not an argument of the
  # request; what `change_in` decides is, at the wrapper's default too.
  asked <- names(request_args(method, "mean"))
  fixed_by_name <- derived_args_for(method, "mean", NULL)
  for (nm in setdiff(intersect(names(out), names(fixed_by_name)), asked)) {
    if (identical(out[[nm]], fixed_by_name[[nm]])) out[[nm]] <- NULL
  }
  for (nm in setdiff(asked, names(out))) {
    v <- tryCatch(get(nm, envir = frame, inherits = FALSE),
                  error = function(e) NULL)
    if (is.character(v) && length(v) == 1L) out[[nm]] <- v
  }
  record_engine_args(out, n, not_recovered = lost)
}

# Internal: add the engine arguments a fit was made with to a re-run
# request. A name the caller gave wins. A per-observation argument belongs
# to the series the fit was made on, so a tool that perturbs that series
# cannot replay it, and running without it would fit another model.
#' @noRd
replay_engine_args <- function(object, dots, what, keep_seed = TRUE) {
  ea <- object$engine_args
  if (is.null(ea)) return(dots)
  need <- setdiff(attr(ea, "per_observation"), names(dots))
  if (length(need)) {
    cpt_abort("`", what, "` re-runs the detector on a changed series, and ",
              "this fit used ", paste0("`", need, "`", collapse = " and "),
              ", which holds one value per observation. The result does not ",
              "store it, and a re-run without it would fit a different ",
              "model. Re-run the original call on the changed data yourself.",
              class = "capability_absent",
              data = list(method = scalar_chr(object$method),
                          argument = need))
  }
  lost <- setdiff(attr(ea, "not_recovered"), names(dots))
  if (length(lost)) {
    cpt_warn("`", what, "` re-runs the detector without ",
             paste0("`", lost, "`", collapse = " and "), ": the value the ",
             "fit used could not be recovered from the call. Pass it through ",
             "`...` to `", what, "`, or fit with cpt_detect(), which records ",
             "every argument.", class = "argument_ignored",
             data = list(argument = lost))
  }
  # A `change_in` given to the tool asks for something else than the fit did,
  # so the arguments that spelled out the fit's own request do not apply.
  own_request <- if ("change_in" %in% names(dots)) {
    names(request_args(scalar_chr(object$method), "mean"))
  }
  for (nm in setdiff(names(ea), c(names(dots), own_request))) {
    if (identical(nm, "seed") && !keep_seed) next
    dots[[nm]] <- ea[[nm]]
  }
  dots
}

# Internal: does the fit record an engine argument that decides what is
# detected (`family = "ar"`, `running_stat = "autocorr"`)? Then the label on
# the result need not be something `change_in` can ask for: the argument
# asks for it.
#' @noRd
engine_args_set_model <- function(object) {
  choices <- method_choices()[[scalar_chr(object$method)]]
  any(names(object$engine_args) %in%
        intersect(names(choices), c("family", "running_stat", "parameter",
                                    "distribution", "contrast", "test.stat",
                                    "target", "models")))
}
