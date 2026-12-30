# Internal: assemble a standard ggcpt object from detected changepoint indices.
#
# Shared by the 0.4.0 wrapper generation. `cp_indices` must already follow the
# package convention ("left": last index of the left segment). `extra_cp_cols`
# is an optional named list of per-changepoint columns (e.g. ci_lower/ci_upper,
# posterior_prob) appended to the changepoints tibble. `fitted` is an optional
# length-n engine-fitted signal stored as a `fitted` column on `$data` and used
# by `autoplot(show_fit = TRUE)` and `augment()`. `data_wide` is an optional
# tibble (index + one column per coordinate) for multivariate input.
#
# 0.5.0 adds two more optional slots, both defaulted off and both following
# the `data_wide` precedent (present only when an engine supplies them, and
# tested for before use):
#   `regions`     a tibble of significance regions (start, end, ...) for the
#                 interval-valued methods -- NSP returns intervals that must
#                 each contain a change, which is not a point estimate and
#                 must not be squeezed into one.
#   `diagnostics` a named list of engine internals (the detector statistic,
#                 the solution path, a scale-space grid) that
#                 ggcpt_statistic() / ggcpt_solution_path() /
#                 ggcpt_scale_space() render.
#' @noRd
ggcpt_build <- function(data_vec, cp_indices, method, change_in, penalty,
                        fit = NULL, call = NULL, extra_cp_cols = NULL,
                        fitted = NULL, data_wide = NULL, regions = NULL,
                        diagnostics = NULL) {
  n <- length(data_vec)
  data_vec <- as.numeric(data_vec)
  frame <- parent.frame()

  # Build the changepoints tibble before filtering, so the optional extra
  # columns stay row-aligned with their indices through dedup/range checks.
  cp_indices <- as.integer(cp_indices)
  changepoints <- bare_tibble(
    cp = cp_indices,
    cp_value = data_vec[pmax(pmin(cp_indices, n), 1L)]
  )
  if (!is.null(extra_cp_cols)) {
    for (nm in names(extra_cp_cols)) {
      changepoints[[nm]] <- extra_cp_cols[[nm]]
    }
  }
  keep <- !is.na(changepoints$cp) & changepoints$cp >= 1 & changepoints$cp < n
  changepoints <- changepoints[keep, , drop = FALSE]
  changepoints <- changepoints[!duplicated(changepoints$cp), , drop = FALSE]
  changepoints <- changepoints[order(changepoints$cp), , drop = FALSE]

  data_tbl <- bare_tibble(index = seq_len(n), value = data_vec)
  # A wrong-length `fitted` used to be dropped without a word, after which
  # autoplot(show_fit = TRUE) told the user the result "carries no fitted
  # signal" -- about a signal the engine had computed. as_ggcpt() was
  # changed this cycle to ERROR on the same mismatch, which is right for a
  # slot the user filled in; here the signal comes from an engine, and
  # failing the whole detection because its fitted vector came back short
  # would turn a working analysis into no analysis. So warn and drop,
  # naming the method and both lengths, which is the part that was missing.
  # (Of the nine `fitted = TRUE` engines only bfast checked the length
  # itself, and it does so by setting the signal to NULL, so it never
  # reaches this branch.)
  if (!is.null(fitted)) {
    if (length(fitted) == n) {
      data_tbl$fitted <- as.numeric(fitted)
    } else {
      cpt_warn("`", method, "` returned a fitted signal of length ",
               length(fitted), " for a series of length ", n,
               ", so it is dropped: `autoplot(show_fit = TRUE)` and ",
               "`augment()` will report no fitted signal for this result.",
               class = "dropped_input")
    }
  }

  if (nrow(changepoints) == 0) {
    res <- ggcpt_empty(data_vec, method)
    res$change_in <- change_in
    res$penalty <- penalty
    res$fit <- fit
    res$call <- record_call(call)
    res$data <- data_tbl
    res$data_wide <- data_wide
    res$regions <- normalise_regions(regions, n)
    res$diagnostics <- diagnostics
    res$versions <- version_stamp(method)
    res$engine_args <- wrapper_engine_args(call, frame, method, n)
    return(res)
  }

  res <- new_ggcpt(
    changepoints = changepoints,
    segments = build_segments(data_vec, changepoints$cp),
    data = data_tbl,
    method = method,
    change_in = change_in,
    penalty = penalty,
    fit = fit,
    call = record_call(call),
    cp_convention = "left"
  )
  res$data_wide <- data_wide
  res$regions <- normalise_regions(regions, n)
  res$diagnostics <- diagnostics
  res$versions <- version_stamp(method)
  res$engine_args <- wrapper_engine_args(call, frame, method, n)
  warn_if_degenerate(res, method)
  res
}

# Internal: tibble() for plain vectors of one length, without its checks and
# its name repair. Those took half the time of a fit, which the tools that
# refit hundreds of times (cpt_calibrate(), the bootstrap, cpt_power())
# paid at every one.
#' @noRd
bare_tibble <- function(...) {
  cols <- list(...)
  tibble::new_tibble(cols, nrow = length(cols[[1L]]))
}

# Internal: several engines refuse a short series from deep inside
# themselves, in their own vocabulary -- two of them with their own typos.
# Measured on a plain vector, the shortest length each accepts, and what it
# says below that:
#
#   wbs          4   "sample size is too small"
#   not          4   "max.length must satisfy 3 < max.lenght <= n"     [sic]
#   wbsts        4   "subscript out of bounds"                   (base R's)
#   taylor       5   "Invalid x argument. 'x' must be a numeric vector"
#   envcpt      12   "Minimum segment legnth is too large to include a
#                     change"                                          [sic]
#   strucchange 15   "minimum segment size must be greater than the number
#                     of regressors"
#   bfast       25   "series is not periodic or has less than two periods"
#
# Not one names the method the caller asked for or the length they gave it,
# and "subscript out of bounds" does not even say the series is the problem.
# Three of the thresholds move with an argument -- `minseglen`, `h`,
# `frequency` -- so a constant guard per wrapper would go stale against its
# own engine. Translating keeps the engine's diagnosis, which is the
# informative half, and adds the two things it never carried.
SHORT_SERIES_PATTERNS <- paste(
  "too small", "max\\.leng", "segment size", "segment legnth",
  "segment length", "not periodic", "two periods",
  "subscript out of bounds", "Invalid x argument",
  # wbsts below 8 observations, where there are not two wavelet scales
  "at least two scales",
  sep = "|")

#' @noRd
rethrow_short_series <- function(e, method, n, hint = NULL) {
  msg <- gsub("\\s+", " ", conditionMessage(e))
  if (!grepl(SHORT_SERIES_PATTERNS, msg)) stop(e)
  # Engine messages do not end in punctuation, so quote them and close the
  # sentence -- otherwise the hint runs straight on from the engine's last
  # word ("... less than two periods `bfast` needs at least ...").
  msg <- sub("[.;:, ]+$", "", msg)
  cpt_abort("Method `", method, "` could not segment a series of ", n,
            " observation(s). The engine reported: \"", msg, "\".",
            if (!is.null(hint)) paste0(" ", hint) else "",
            class = "short_series",
            data = list(method = method, n = n), parent = e)
}

#' @noRd
engine_short_series <- function(expr, method, n, hint = NULL) {
  tryCatch(expr, error = function(e) rethrow_short_series(e, method, n, hint))
}

# Internal: a segmentation in which every observation is its own segment is
# not a segmentation, it is a failure to segment -- and several engines
# produce exactly that on a series that is too short for them rather than
# refusing it. Measured at n = 3: pelt, fpop, wbs2, tguh, smuce, decafs and
# nsp all report a changepoint after every observation; at n = 5, wbs2,
# decafs and nsp still do. The threshold is engine-specific, so a blanket
# minimum in validate_data() would refuse calls that work; saying what
# happened is the honest alternative to returning the number silently.
#' @noRd
warn_if_degenerate <- function(res, method) {
  n <- nrow(res$data)
  k <- nrow(res$changepoints)
  if (n <= 2L || k != n - 1L) return(invisible(res))

  # Two different situations produce it, and blaming the wrong one is worse
  # than saying nothing: a zero penalty makes one segment per observation
  # the *correct* unpenalised optimum (`penalty = "None"` on an fpop fit
  # resolves to 0 and returns n - 1 changepoints on any length of series),
  # whereas a positive penalty reaching the same place means the series is
  # too short for the engine.
  pen <- res$penalty$value
  zero_penalty <- is.numeric(pen) && length(pen) == 1L &&
    is.finite(pen) && pen == 0
  cpt_warn("`", method, "` put a changepoint after every observation: ", k,
           " changepoint(s) on ", n, " observation(s), so every segment is ",
           "one point long. ",
           if (zero_penalty) {
             paste0("With a penalty of 0 that is the unpenalised optimum, ",
                    "not a segmentation; give `penalty` a positive value.")
           } else {
             paste0("That is a failure to segment rather than a ",
                    "segmentation: the series is too short for this engine.")
           }, class = "degenerate")
  invisible(res)
}

# Internal: normalise the optional `regions` slot to a tibble with integer
# `start`/`end` clipped to the series, dropping anything unusable. Returns
# NULL when there is nothing to store, so `is.null(res$regions)` stays the
# test for "this engine does not do regions".
#' @noRd
normalise_regions <- function(regions, n) {
  if (is.null(regions)) return(NULL)
  if (is.matrix(regions)) {
    if (ncol(regions) < 2L) {
      cpt_abort("`regions` must have at least two columns (start, end).",
                class = "bad_argument")
    }
    cn <- colnames(regions)
    regions <- tibble::as_tibble(as.data.frame(regions),
                                 .name_repair = "minimal")
    if (is.null(cn)) names(regions)[1:2] <- c("start", "end")
  }
  regions <- tibble::as_tibble(regions)
  if (!all(c("start", "end") %in% names(regions))) {
    if (ncol(regions) < 2L) {
      cpt_abort("`regions` must have `start` and `end` columns.",
                class = "bad_argument")
    }
    names(regions)[1:2] <- c("start", "end")
  }
  if (nrow(regions) == 0) {
    regions$start <- integer(0)
    regions$end <- integer(0)
    return(regions)
  }
  # as.integer() again after the clip: pmin() against a double `n` would
  # silently widen the columns back to double, and `cpt_regions()` derives
  # `length` from them.
  regions$start <- as.integer(pmax(1L, pmin(as.integer(round(regions$start)),
                                            n)))
  regions$end <- as.integer(pmax(1L, pmin(as.integer(round(regions$end)), n)))
  # Drop the unusable rows BEFORE the flip below, not after it. A missing
  # bound made `start > end` NA, so `if (any(flip))` stopped with base R's
  # "missing value where TRUE/FALSE needed" when no other row was reversed,
  # and "NAs are not allowed in subscripted assignments" when one was:
  # `as_ggcpt(60, x, regions = data.frame(start = c(50, NA), end = c(70,
  # 80)))` failed outright instead of keeping the one usable region.
  keep <- !is.na(regions$start) & !is.na(regions$end)
  regions <- regions[keep, , drop = FALSE]
  # An interval given the other way round is a data-entry slip, not a
  # different meaning; ordering it is what every plotting call assumes.
  flip <- regions$start > regions$end
  if (any(flip)) {
    tmp <- regions$start[flip]
    regions$start[flip] <- regions$end[flip]
    regions$end[flip] <- tmp
  }
  regions[order(regions$start, regions$end), , drop = FALSE]
}

# Internal: leave the caller's search path as we found it. Two engines
# mutate it. `fabisearch` needs NMF *attached* rather than loaded, and
# attaching NMF brings its own Depends (Biobase, BiocGenerics) and its
# foreach/doParallel/doRNG stack with it -- eight packages measured, where
# the wrapper only ever detached NMF itself. `bcp::bcp()` calls
# `require(bcp)` in its own body, so every call attaches `package:bcp` and
# `package:grid` (bcp's Depends). Neither is something a detection call
# should do to a user's session.
#
# Only what *this* call added is detached, so a package the user had already
# attached is untouched, and `search()` lists the most recently attached
# first, which is the order they have to go in.
#
# The attach also *speaks*: `require()` announces itself with
# `packageStartupMessage()`, so a plain `bcp_wrapper()` call printed
# "Loading required package: bcp" and "Loading required package: grid" on
# stderr -- restoring the search path silently was not enough, because the
# noise had already been emitted. Suppressing only package startup messages
# leaves the engine's own `message()` and `warning()` output intact.
#' @noRd
with_search_path_restored <- function(expr) {
  before <- search()
  on.exit({
    for (p in setdiff(search(), before)) {
      try(detach(p, character.only = TRUE, unload = FALSE), silent = TRUE)
    }
  }, add = TRUE)
  suppressPackageStartupMessages(force(expr))
}

# Internal: run `expr`, then give foreach's registered %dopar% backend back
# as it was. kcpRS::kcpRS() calls registerDoParallel() on a cluster it then
# stops, so after any `kcp` call every later %dopar% in the session failed
# with "invalid connection" or waited on the dead socket: fabisearch's own
# search did, from inside the test suite, and so would the caller's code.
# foreach keeps the registration in `.foreachGlobals` (setDoPar() writes
# `fun`, `data` and `info` there, and getDoParRegistered() asks whether
# `fun` exists) and exports no getter for it, so it is saved and put back
# there. Nothing is registered for the duration, so a call runs on
# whatever the caller had.
#' @noRd
with_foreach_restored <- function(expr) {
  globals <- function() {
    if (!isNamespaceLoaded("foreach")) return(NULL)
    ns <- asNamespace("foreach")
    if (!exists(".foreachGlobals", envir = ns, inherits = FALSE)) return(NULL)
    get(".foreachGlobals", envir = ns, inherits = FALSE)
  }
  fields <- c("fun", "data", "info")
  g <- globals()
  saved <- if (!is.null(g)) {
    mget(fields[vapply(fields, exists, logical(1), envir = g,
                       inherits = FALSE)], envir = g)
  }
  on.exit({
    g <- globals()
    if (!is.null(g)) {
      rm(list = intersect(fields, ls(g, all.names = TRUE)), envir = g)
      for (f in names(saved)) assign(f, saved[[f]], envir = g)
    }
  }, add = TRUE)
  force(expr)
}

# Internal: check that an optional engine package is installed.
#' @noRd
need_pkg <- function(pkg) {
  # Loading an engine's namespace can warn about the machine rather than the
  # data: `mosum` reaches tcltk through plot3D and misc3d, so on any headless
  # box -- a server, a container, a CI runner, a cluster node -- the first
  # `cpt_scale_space()` call warns "no DISPLAY variable so Tk is not
  # available". That is never actionable here, and a load that warns still
  # succeeds; a load that fails returns FALSE and is reported below.
  #
  # It can also *message* about the library rather than the data. `bfast`
  # pulls in `strucchangeRcpp`, which overwrites `strucchange`'s S3
  # methods, so R announced the overwrite -- a table of method names on
  # stderr -- on every `cpt_detect(x, method = "bfast")` call. Nothing the
  # caller can act on: they did not ask for either package and cannot stop
  # one shadowing the other. Measured for the thing that would matter if it
  # were true: running bfast first does NOT change what `strucchange`
  # answers. Before and after, the same changepoint at 60 and the same
  # interval [59, 61] -- strucchangeRcpp is loaded but never attached, so
  # this package's own use of strucchange is unaffected.
  #
  # Suppressed here and only here, because this function's job is to make
  # the engine available; the fit runs afterwards, outside this call, so
  # nothing an engine says about the data can be hidden by it.
  if (suppressMessages(suppressWarnings(
        requireNamespace(pkg, quietly = TRUE)))) {
    return(invisible(TRUE))
  }
  # An engine that is installed and will not load needs different advice
  # from one that is missing. On 2026-10-12 crops 1.0.5 stopped exporting
  # the S4 plot() and summary() methods that cpop 1.0.9 re-exports, so every
  # installed cpop failed in loadNamespace(), and this error told its users
  # to install the package they already had. The load error names the
  # package that broke.
  why <- if (engine_installed(pkg)) engine_load_error(pkg)
  if (!is.null(why)) {
    cpt_abort("Package '", pkg, "' is installed but does not load: ", why,
              if (!grepl("[.!?]$", why)) ".",
              " The failure is in '", pkg, "' or a package it depends on.",
              class = "engine_missing",
              data = list(package = pkg, install = install_hint(pkg),
                          load_error = why))
  }
  cpt_abort("Package '", pkg, "' is required. ", "Install it with ",
            install_hint(pkg), ".", class = "engine_missing",
            data = list(package = pkg, install = install_hint(pkg)))
}

# Internal: why an installed package will not load, as loadNamespace() puts
# it (requireNamespace() only answers FALSE), or NULL if it loads.
#' @noRd
engine_load_error <- function(pkg) {
  tryCatch({
    suppressMessages(suppressWarnings(loadNamespace(pkg)))
    NULL
  }, error = function(e) gsub("\\s+", " ", trimws(conditionMessage(e))))
}

# Internal: suggested engines that CRAN no longer serves, and the repository
# that does. DESCRIPTION declares the same repositories in
# `Additional_repositories`, which is what CRAN policy asks of a suggested
# package outside the mainstream repositories; a test keeps the two in
# agreement, and the weekly all-engines workflow fails when a declared
# dependency leaves CRAN without an entry here.
#
# Both come from the package website, which serves the last CRAN release of
# every dependency CRAN has archived as a CRAN-like repository
# (`.github/off-cran.R` builds it on each pkgdown deploy):
#
# - `fpop`, archived on 2026-09-14 at its maintainer's request. R-Forge
#   still builds it, and 0.5.0 to 0.7.0 sent users there, but R-Forge was
#   the one repository CRAN's own checks could not rely on: 0.7.0's
#   debian-clang check reported "Additional repositories with no packages:
#   https://R-Forge.R-project.org", the same note 0.5.0's debian-gcc check
#   gave, because R-Forge did not answer when the check ran. The website
#   serves the release every CI run tests against, so that is now the
#   advice, and the only repository DESCRIPTION declares.
# - `ocp`, archived on 2026-10-12 over two documentation notes, has no
#   other home: its GitHub repository has not changed since 2021, and
#   r-universe drops an archived package after 60 days.
#' @noRd
engine_repos <- function() {
  c(fpop = "https://pursuitofdatascience.github.io/ggchangepoint/repo",
    ocp = "https://pursuitofdatascience.github.io/ggchangepoint/repo")
}

# Internal: the R version an engine needs where it is later than this
# package's own, or NULL.
#' @noRd
engine_needs_r <- function(pkg) {
  list(hdbinseg = "4.5.0")[[pkg]]
}

# Internal: the install.packages() call that fetches `pkg`, as text for an
# error message. A bare install.packages('fpop') fails with "package 'fpop'
# is not available", so the repository has to be part of the advice.
#' @noRd
install_hint <- function(pkg) {
  repo <- engine_repos()[pkg]
  if (is.na(repo)) {
    hint <- paste0("install.packages('", pkg, "')")
    needs <- engine_needs_r(pkg)
    # "package 'hdbinseg' is not available for this version of R" is all
    # install.packages() says on an older one.
    if (!is.null(needs) && getRversion() < needs) {
      hint <- paste0(hint, ", after updating R: '", pkg, "' needs R ", needs,
                     " or later and this is ", as.character(getRversion()))
    }
    return(hint)
  }
  paste0("install.packages('", pkg, "', repos = '", repo, "')")
}

# Internal: coerce input for a univariate wrapper. Accepts vectors and
# single-column matrices/data frames; errors on wider input instead of
# silently flattening it column-major.
#' @noRd
as_uni_vector <- function(x, method) {
  if (is.matrix(x) || is.data.frame(x)) {
    X <- as.matrix(x)
    if (ncol(X) > 1) {
      # The tools that resample or re-fit one series (cpt_stability(),
      # cpt_select(), cpt_sensitivity(), cpt_label_error_curve()) pass the
      # detector the caller chose, which may well be multivariate -- and
      # "Method `ecp` is univariate" then told them something false about
      # the method rather than the true thing about the function.
      reg <- full_registry()
      mv <- isTRUE(reg$multivariate[match(method, reg$method)])
      if (mv) {
        cpt_abort("`x` has ", ncol(X), " columns, but this function works on ",
                   "a ", "single series, even with `method = \"", method,
                  "\"`, which ", "is multivariate. Pass one column, or run ",
                   "the multivariate ", "fit with cpt_detect() directly.",
                  class = "wrong_dimension")
      }
      cpt_abort("Method `", method, "` is univariate, but `x` has ", ncol(X),
                " columns. See cpt_methods() for multivariate methods.",
                class = "wrong_dimension")
    }
    # A zero-column frame reaches `X[, 1]` and stops with base R's
    # "subscript out of bounds", which names neither the argument nor this
    # package.
    if (ncol(X) == 0L) {
      cpt_abort("`x` is empty: it has no columns to detect on.",
                class = "wrong_dimension")
    }
    return(as.numeric(X[, 1]))
  }
  coerce_series_values(x)
}

# Internal: TRUE when a series carries no variation at all. Exact equality
# (rather than a tolerance) is deliberate: only a genuinely flat series is
# degenerate, and a series with tiny-but-real fluctuation should still be
# handed to the engine.
#' @noRd
is_constant <- function(v) {
  v <- v[is.finite(v)]
  length(v) == 0L || max(v) == min(v)
}

# Internal: which coordinates of a matrix are flat. Engines that standardise
# each coordinate (inspect, NP-MOJO, kcpRS) divide by an estimated standard
# deviation, so a flat coordinate turns their statistics into NaN and they
# fail with an opaque error -- even when the other coordinates carry a real
# change. A flat coordinate also carries no changepoint information, so
# dropping it loses nothing.
#' @noRd
constant_cols <- function(X) {
  vapply(seq_len(ncol(X)), function(j) is_constant(X[, j]), logical(1))
}

# Internal: drop flat coordinates before handing a matrix to such an engine,
# telling the user which went. Returns NULL when nothing is left to detect on.
#' @noRd
drop_constant_cols <- function(X, method) {
  flat <- constant_cols(X)
  if (!any(flat)) return(X)
  if (all(flat)) return(NULL)
  cpt_warn("Dropping constant coordinate(s) ",
           paste(colnames(X)[flat], collapse = ", "), " before running `",
           method, "`: a flat coordinate carries no changepoint information ",
            "and ", "makes the engine's standardised statistics undefined.",
           class = "dropped_input")
  X[, !flat, drop = FALSE]
}

# Internal: normalise multivariate input to a numeric matrix and build the
# wide data tibble stored on the ggcpt object.
#' @noRd
as_mv_matrix <- function(x, arg = "x") {
  # as.matrix(NULL) stops with "'data' must be of a vector type, was 'NULL'",
  # which says nothing about this package or which argument was empty. `arg`
  # exists for the same reason: the caller's argument is often `baseline`,
  # `new_obs` or `series` rather than `x`, and naming `x` sends the reader
  # looking for an argument the function they called does not have.
  if (is.null(x) || length(x) == 0L) {
    cpt_abort("`", arg, "` is empty: a multivariate series needs at least one ",
              "column with at least 3 observations.", class = "short_series")
  }
  X <- as.matrix(x)
  if (!is.numeric(X)) {
    cpt_abort("`", arg, "` must be numeric.", nonnumeric_columns_note(x),
              class = "bad_type")
  }
  if (is.null(colnames(X))) {
    colnames(X) <- paste0("V", seq_len(ncol(X)))
  }
  X
}

#' @noRd
mv_data_wide <- function(X) {
  # The coordinates become columns alongside the position column added below,
  # so their names must be unique both from "index" and from each other --
  # a matrix may legally carry duplicate colnames, and add_column() rejects
  # the frame if any survive. Deduplicating against a leading "index" handles
  # both collisions in one pass. "index_value" is where attach_index() puts
  # the time index, so a coordinate of that name would be read as one.
  cn <- colnames(X)
  if (is.null(cn)) cn <- paste0("V", seq_len(ncol(X)))
  colnames(X) <- make.unique(c("index", "index_value", cn))[-(1:2)]
  out <- tibble::as_tibble(as.data.frame(X, check.names = FALSE),
                           .name_repair = "minimal")
  tibble::add_column(out, index = seq_len(nrow(X)), .before = 1)
}

# Internal: the coordinates of a multivariate result as a matrix, without the
# position and time columns `$data_wide` keeps beside them; NULL for a
# univariate one. Code that dropped "index" alone read the dates of an
# indexed fit as one more coordinate.
#' @noRd
wide_values <- function(x) {
  w <- x$data_wide
  if (is.null(w)) return(NULL)
  as.matrix(w[, setdiff(names(w), c("index", "index_value")), drop = FALSE])
}

# Internal: the call a result records, with any bulky value inlined into it
# replaced by a placeholder naming what it was. `do.call(cpt_detect,
# list(x, method = "pelt"))` records the series itself as `x`, so a
# 1,000-point fit carried a 31 KB call: `as_json(fit, data = FALSE)` still
# wrote every value, and cpt_report() printed them all under "Call:". A
# literal short enough to replay (a penalty, a `Q`, a window) is kept, and
# so is anything written as a name or an expression.
#'
#' `do.call(cpt_detect, ...)` also puts the function itself at the head of
#' the call, and deparsing that printed its whole source; the head becomes
#' the function's name (`name`, or the export it is identical to).
#' @noRd
record_call <- function(call, name = NULL) {
  if (!is.call(call)) return(call)
  if (is.function(call[[1]])) {
    call[[1]] <- as.name(name %||% function_name(call[[1]]))
  }
  if (length(call) < 2L) return(call)
  args <- as.list(call)
  for (i in seq_along(args)[-1]) {
    v <- args[[i]]
    if (is.null(v) || is.name(v) || is.call(v)) next
    bulky <- if (is.atomic(v)) {
      length(v) > 20L
    } else {
      !is.list(v) || is.data.frame(v) || length(v) > 20L ||
        utils::object.size(v) > 2048
    }
    if (bulky) args[[i]] <- as.name(paste0("<", describe_value(v), ">"))
  }
  as.call(args)
}

# Internal: the exported name of a function of this package, for
# record_call(); "<function>" for anything else.
#' @noRd
function_name <- function(f) {
  # The re-running tools reach here with cpt_detect() itself, once per
  # replicate, so that one is checked before the search.
  if (identical(f, cpt_detect)) return("cpt_detect")
  ns <- asNamespace("ggchangepoint")
  for (nm in getNamespaceExports(ns)) {
    g <- get0(nm, envir = ns, inherits = FALSE)
    if (is.function(g) && identical(g, f)) return(nm)
  }
  "<function>"
}

# Internal: a short description of a value, for record_call().
#' @noRd
describe_value <- function(v) {
  d <- dim(v)
  if (length(d) == 2L) {
    return(paste0(class(v)[1], " ", d[1], " x ", d[2]))
  }
  if (is.function(v)) return("function")
  if (is.atomic(v) || is.list(v)) {
    return(paste0(class(v)[1], "[", length(v), "]"))
  }
  class(v)[1]
}
