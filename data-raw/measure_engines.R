# Measure the engines: the numbers behind the registry's measured columns
# and the package's data tables. Every column here replaced a hand-written
# list that turned out to be wrong somewhere (roadmap §176, §184, §187,
# §205), so none of them is written by hand any more.
#
# Run from the package root with a pinned R, one part at a time:
#   module load R/4.4.1
#   Rscript data-raw/measure_engines.R invariance   # §179, §184
#   Rscript data-raw/measure_engines.R noise        # §187, §189
#   Rscript data-raw/measure_engines.R datatype     # §246
#   Rscript data-raw/measure_engines.R runtime      # §208 (serial, see below)
#   Rscript data-raw/measure_engines.R null         # §211 (needs runtime.csv)
# then `Rscript data-raw/build_measured_data.R` to turn the CSVs into the
# package's data sets. Parts write to data-raw/measurements/<part>.csv;
# with MEASURE_METHODS=a,b only those methods run, and the result goes to
# <part>_subset.csv for you to merge.
#
# Workers: MEASURE_CORES (default 1). Every engine call runs inside a
# callr subprocess with a timeout, so a hang or a C-level stall costs one
# cell, not the run. The runtime part is always serial: contention can only
# inflate a timing (§208.1), so it is measured with nothing else running.
# Set OPENBLAS_NUM_THREADS=1 (or your BLAS's equivalent) when MEASURE_CORES
# is above 1: every worker otherwise starts a thread per core.
# MEASURE_RESUME names a directory in which each finished task of the noise,
# datatype and null parts is kept, so that a run stopped by a time limit is
# continued rather than repeated. Empty it when the package changes.
# MEASURE_SHARD=2/3 runs every third task of the null part, starting at the
# second, and writes no CSV: with MEASURE_RESUME shared, several nodes work
# through one plan and a last run without it collects their results.
# MEASURE_LIB names a library holding an installed build of the package.
# The runtime part needs one and makes it if none is named; the other parts
# use it when it is there, which saves each subprocess a load_all().
suppressMessages({
  library(parallel)
})
args <- commandArgs(trailingOnly = TRUE)
part <- if (length(args)) args[1] else "invariance"
cores <- as.integer(Sys.getenv("MEASURE_CORES", "1"))
root <- normalizePath(".")
out_dir <- file.path(root, "data-raw", "measurements")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
options(rgl.useNULL = TRUE)

suppressMessages(pkgload::load_all(root, quiet = TRUE))
`%||%` <- function(a, b) if (is.null(a)) b else a
reg <- ggchangepoint:::builtin_registry_core()
skip <- c("fabisearch", "mcp")
installed <- vapply(reg$engine, ggchangepoint:::engine_installed, logical(1))
reg <- reg[installed & !reg$method %in% skip, , drop = FALSE]
only <- Sys.getenv("MEASURE_METHODS")
if (nzchar(only)) reg <- reg[reg$method %in% strsplit(only, ",")[[1]], ]
has_seed <- function(m) {
  w <- get(reg$wrapper[reg$method == m], asNamespace("ggchangepoint"))
  "seed" %in% names(formals(w))
}

# One engine's cells, in a subprocess with a timeout. `body` is a function
# of the method name returning a data frame; it runs with the package
# loaded and warnings muffled.
run_isolated <- function(m, body, timeout, extra = list()) {
  helpers <- list(detect_cps = detect_cps, noise_settings = noise_settings,
                  draw_noise = draw_noise, `%||%` = `%||%`)
  res <- tryCatch(
    callr::r(function(root, lib, m, body, helpers, extra) {
      options(rgl.useNULL = TRUE, warn = -1)
      if (nzchar(lib)) {
        suppressMessages(library(ggchangepoint, lib.loc = lib))
      } else {
        suppressMessages(pkgload::load_all(root, quiet = TRUE))
      }
      for (h in names(helpers)) assign(h, helpers[[h]], envir = globalenv())
      environment(body) <- globalenv()
      do.call(body, c(list(m), extra))
    }, args = list(root = root, lib = Sys.getenv("MEASURE_LIB"), m = m,
                   body = body, helpers = helpers, extra = extra),
    timeout = timeout),
    error = function(e) {
      data.frame(method = m, error = substr(conditionMessage(e), 1, 120))
    })
  res
}

# A detection that never errors: the changepoints, or NA on failure.
detect_cps <- function(x, m, ...) {
  a <- list(x, method = m, ...)
  w <- get(ggchangepoint:::builtin_registry_core()$wrapper[
    ggchangepoint:::builtin_registry_core()$method == m],
    asNamespace("ggchangepoint"))
  if ("seed" %in% names(formals(w)) && is.null(a$seed)) a$seed <- 1
  r <- tryCatch(suppressWarnings(suppressMessages(
    do.call(ggchangepoint::cpt_detect, a))), error = function(e) NULL)
  if (is.null(r)) NA_integer_ else r$changepoints$cp
}

# ---- invariances (§179, §184) ------------------------------------------------
invariance_body <- function(m) {
  reg <- ggchangepoint:::builtin_registry_core()
  uni <- reg$univariate[reg$method == m]
  detect_cps <- get("detect_cps", envir = globalenv())
  same <- function(a, b, tol = 1) {
    if (anyNA(a) || anyNA(b)) return(NA)
    length(a) == length(b) && (length(a) == 0 ||
      all(abs(sort(a) - sort(b)) <= tol))
  }
  rows <- lapply(1:5, function(r) {
    set.seed(1790 + r)
    base <- c(stats::rnorm(70), stats::rnorm(70, 3), stats::rnorm(60))
    x <- if (uni) base else cbind(base, c(stats::rnorm(70),
                                          stats::rnorm(70, 3),
                                          stats::rnorm(60)),
                                  stats::rnorm(200))
    n <- 200
    rev_x <- if (uni) rev(x) else x[nrow(x):1, , drop = FALSE]
    cat_x <- if (uni) c(x, x) else rbind(x, x)
    dup_x <- if (uni) x[rep(seq_len(n), each = 2)] else
      x[rep(seq_len(n), each = 2), , drop = FALSE]
    c0 <- detect_cps(x, m)
    c10 <- detect_cps(x * 10, m)
    c01 <- detect_cps(x * 0.1, m)
    csh <- detect_cps(x + 100, m)
    crv <- detect_cps(rev_x, m)
    ccat <- detect_cps(cat_x, m)
    cdup <- detect_cps(dup_x, m)
    data.frame(
      method = m, rep = r,
      k = if (anyNA(c0)) NA else length(c0),
      scale = same(c0, c10) && same(c0, c01),
      shift = same(c0, csh),
      reversal = if (anyNA(crv)) NA else same(c0, n - crv, tol = 2),
      concat_k = if (anyNA(ccat)) NA else length(ccat),
      dup_k = if (anyNA(cdup)) NA else length(cdup))
  })
  do.call(rbind, rows)
}

# ---- noise regimes (§187, §189) -------------------------------------------
# Each has mean 0 and, over the series, a variance near 1.
draw_noise <- function(regime, n) {
  switch(regime,
    iid = stats::rnorm(n),
    heavy = stats::rt(n, df = 3) / sqrt(3),
    ar1 = as.numeric(stats::arima.sim(list(ar = 0.7), n)) * sqrt(1 - 0.49),
    hetero = stats::rnorm(n) * rep(c(0.5, 1, 2.5), each = ceiling(n / 3))[
      seq_len(n)])
}
# Each engine at its default and at every setting of its noise-model
# argument, so a recommendation can be a call rather than a name.
noise_settings <- list(
  smuce = list(default = list(), `family = "hsmuce"` = list(family = "hsmuce")),
  nsp = list(default = list(), `variant = "selfnorm"` = list(variant = "selfnorm"),
             `variant = "ar"` = list(variant = "ar")),
  fastcpd = list(default = list(), `family = "ar"` = list(family = "ar",
                                                          order = 1)),
  cpm = list(default = list(), `cpm_type = "Student"` =
               list(cpm_type = "Student")),
  pelt = list(default = list(), `change_in = "meanvar"` =
                list(change_in = "meanvar")),
  binseg = list(default = list(), `change_in = "meanvar"` =
                  list(change_in = "meanvar")),
  gfpop = list(default = list(), `robust_k = 3` = list(robust_k = 3))
)
noise_body <- function(m) {
  settings <- get("noise_settings", envir = globalenv())[[m]] %||%
    list(default = list())
  detect_cps <- get("detect_cps", envir = globalenv())
  regimes <- c("iid", "heavy", "ar1", "hetero")
  out <- list()
  for (st in names(settings)) for (rg in regimes) for (r in 1:40) {
    set.seed(1870 + r)
    n <- 300
    mu <- rep(c(0, 2, 0), each = 100)
    e <- draw_noise(rg, n)
    cps <- do.call(detect_cps, c(list(mu + e, m), settings[[st]]))
    ok <- !anyNA(cps)
    hits <- if (ok) sum(vapply(c(100, 200), function(t) any(abs(cps - t) <= 10),
                               logical(1))) else NA
    fp <- if (ok) sum(vapply(cps, function(c) all(abs(c - c(100, 200)) > 10),
                             logical(1))) else NA
    out[[length(out) + 1]] <- data.frame(method = m, setting = st,
                                         regime = rg, rep = r, hits = hits,
                                         fp = fp)
  }
  do.call(rbind, out)
}

# ---- data types (§246) -------------------------------------------------------
# Each engine with the cost it uses by default and, where it can fit the
# data's own family, with that too: those are two different calls.
datatype_body <- function(m) {
  detect_cps <- get("detect_cps", envir = globalenv())
  fits <- function(family) {
    tab <- ggchangepoint:::family_translation()
    any(tab$method == m & tab$change_in == "mean" & tab$family == family,
        na.rm = TRUE)
  }
  out <- list()
  for (tp in c("gaussian", "bernoulli", "poisson", "proportion")) {
    fam <- switch(tp, bernoulli = "binomial", poisson = "poisson", "")
    settings <- list(default = list())
    if (nzchar(fam) && fits(fam)) {
      settings[[paste0("family = \"", fam, "\"")]] <- list(family = fam)
    }
    for (st in names(settings)) for (r in 1:40) {
      set.seed(2460 + r)
      n <- 400
      x <- switch(tp,
        gaussian = c(stats::rnorm(200), stats::rnorm(200, 1.4)),
        bernoulli = c(stats::rbinom(200, 1, 0.15), stats::rbinom(200, 1, 0.75)),
        poisson = c(stats::rpois(200, 2), stats::rpois(200, 10)),
        proportion = c(stats::rbinom(200, 20, 0.25),
                       stats::rbinom(200, 20, 0.6)) / 20)
      cps <- do.call(detect_cps, c(list(x, m), settings[[st]]))
      ok <- !anyNA(cps)
      out[[length(out) + 1]] <- data.frame(
        method = m, setting = st, data_type = tp, rep = r,
        hit = if (ok) any(abs(cps - 200) <= 20) else NA,
        fp = if (ok) sum(abs(cps - 200) > 20) else NA)
    }
  }
  do.call(rbind, out)
}

# ---- false positives without a change (§211) ----------------------------------
# Pure noise, at the lengths people have. A rate measured on 300 independent
# observations says little about 5,000 correlated ones: `pelt` reports 1.3
# changes at the first length and 11 at the second. So every noise regime is
# run at 300, 1,000 and 5,000, and independent noise at 10,000 and 100,000
# too, with every setting of the noise-model argument.
#
# One task per method, setting, regime and length. It gets as many
# replicates as fit in NULL_BUDGET seconds (default 900) at the speed the
# runtime table measured, up to the number wanted, and is left out when
# fewer than eight fit or one fit takes over two minutes: the O(n^2)
# engines would need tens of gigabytes at n = 100,000 before any timeout.
null_body <- function(m, setting, regime, n, reps) {
  detect_cps <- get("detect_cps", envir = globalenv())
  a <- (get("noise_settings", envir = globalenv())[[m]] %||%
          list(default = list()))[[setting]]
  out <- lapply(seq_len(reps), function(r) {
    set.seed(2110 + r)
    cps <- do.call(detect_cps, c(list(draw_noise(regime, n), m), a))
    data.frame(method = m, setting = setting, noise = regime, n = n, rep = r,
               fp = if (anyNA(cps)) NA else length(cps))
  })
  do.call(rbind, out)
}

# Seconds one fit takes at n, read off the runtime table on log scales. A
# length at which the engine failed, or a longer one, is not attempted.
expected_seconds <- function(m, n, rt) {
  d <- rt[rt$method == m, , drop = FALSE]
  if (any(d$status != "ok" & d$n <= n)) return(Inf)
  d <- d[d$status == "ok" & is.finite(d$seconds), , drop = FALSE]
  if (!nrow(d)) return(Inf)
  s <- pmax(d$seconds, 0.02)
  if (n <= min(d$n)) return(s[which.min(d$n)] * n / min(d$n))
  if (n <= max(d$n)) {
    return(exp(stats::approx(log(d$n), log(s), xout = log(n))$y))
  }
  s[which.max(d$n)] * (n / max(d$n))^2
}

null_plan <- function(rt, budget) {
  uni <- reg$method[reg$univariate]
  want <- rbind(
    expand.grid(regime = c("iid", "heavy", "ar1", "hetero"),
                n = c(300, 1000, 5000), stringsAsFactors = FALSE),
    data.frame(regime = "iid", n = c(1e4, 1e5)))
  want$reps <- c(`300` = 50, `1000` = 50, `5000` = 20, `10000` = 10,
                 `1e+05` = 6)[as.character(want$n)]
  rows <- lapply(uni, function(m) {
    st <- names(noise_settings[[m]] %||% list(default = list()))
    d <- merge(data.frame(method = m, setting = st), want)
    d$seconds <- vapply(d$n, function(n) expected_seconds(m, n, rt),
                        numeric(1))
    fit <- pmin(d$reps, floor(budget / d$seconds))
    d$reps <- ifelse(d$seconds <= 120, fit, 0)
    d[d$reps >= pmin(8, want$reps[match(d$n, want$n)]), , drop = FALSE]
  })
  d <- do.call(rbind, rows)
  d[order(-d$seconds * d$reps), , drop = FALSE]
}

# ---- runtime (§208) --------------------------------------------------------------
# Timed against an INSTALLED build, never load_all(): under pkgload nothing
# is byte-compiled, and the JIT compiling each function on its first calls
# added about half a second to every cell (the first draft of this table
# had pelt at 0.6 s for 1,000 points, which an installed build fits in 8
# ms). MEASURE_LIB names a library holding the build to time; without it
# the package is installed into a temporary one first.
runtime_lib <- function() {
  lib <- Sys.getenv("MEASURE_LIB")
  if (nzchar(lib)) return(normalizePath(lib))
  lib <- file.path(tempdir(), "measure-lib")
  dir.create(lib, showWarnings = FALSE)
  utils::install.packages(root, repos = NULL, type = "source", lib = lib,
                          quiet = TRUE)
  lib
}

runtime_cell <- function(m, n, lib, timeout = 120) {
  t0 <- proc.time()[["elapsed"]]
  res <- tryCatch(
    callr::r(function(m, n) {
      options(rgl.useNULL = TRUE, warn = -1)
      suppressMessages(library(ggchangepoint))
      set.seed(2080)
      mu <- rep(c(0, 2, 0, 2, 0), each = ceiling(n / 5))[seq_len(n)]
      x <- mu + stats::rnorm(n)
      reg <- ggchangepoint:::builtin_registry_core()
      if (!reg$univariate[reg$method == m]) {
        x <- cbind(x, stats::rnorm(n), stats::rnorm(n))
      }
      a <- list(x, method = m, keep_fit = FALSE)
      w <- get(reg$wrapper[reg$method == m], asNamespace("ggchangepoint"))
      if ("seed" %in% names(formals(w))) a$seed <- 1
      # A warm-up call on a short series first, so the timing is the fit
      # and not the one-off cost of loading the engine's namespace.
      warm <- a
      warm[[1]] <- if (is.matrix(x)) x[seq_len(min(nrow(x), 200)), ,
                                        drop = FALSE] else
        x[seq_len(min(length(x), 200))]
      try(suppressWarnings(suppressMessages(do.call(cpt_detect, warm))),
          silent = TRUE)
      t1 <- proc.time()[["elapsed"]]
      r <- suppressWarnings(suppressMessages(do.call(cpt_detect, a)))
      list(seconds = proc.time()[["elapsed"]] - t1,
           k = nrow(r$changepoints))
    }, args = list(m = m, n = n), libpath = c(lib, .libPaths()),
    timeout = timeout),
    error = function(e) {
      if (inherits(e, "callr_timeout_error") ||
          grepl("timed out|timeout", conditionMessage(e), ignore.case = TRUE)) {
        list(seconds = NA_real_, k = NA_integer_, status = "timeout")
      } else {
        list(seconds = NA_real_, k = NA_integer_, status = "error",
             msg = substr(conditionMessage(e), 1, 100))
      }
    })
  secs <- res$seconds %||% NA_real_
  status <- res$status %||% if (is.finite(secs)) "ok" else "error"
  data.frame(method = m, n = n, seconds = secs,
             k = res$k %||% NA_integer_, status = status,
             message = res$msg %||% "")
}

# A task's result, from MEASURE_RESUME when an earlier run finished it.
resumed <- function(name, run) {
  dir <- Sys.getenv("MEASURE_RESUME")
  if (!nzchar(dir)) return(run())
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  file <- file.path(dir, paste0(gsub("[^A-Za-z0-9.]+", "_", name), ".rds"))
  if (file.exists(file)) return(readRDS(file))
  out <- run()
  part_file <- paste0(file, ".", Sys.getpid())
  saveRDS(out, part_file)
  file.rename(part_file, file)
  out
}
by_method <- function(body, timeout) {
  uni <- reg$method[reg$univariate]
  # Slowest first, so that no long task is left to start last.
  rt <- utils::read.csv(file.path(out_dir, "runtime.csv"))
  secs <- vapply(uni, expected_seconds, numeric(1), n = 1000, rt = rt)
  mclapply(uni[order(-secs)], function(m) {
    resumed(paste(part, m), function() run_isolated(m, body, timeout))
  }, mc.cores = cores, mc.preschedule = FALSE)
}

methods <- reg$method
t_start <- Sys.time()
result <- switch(part,
  invariance = mclapply(methods, run_isolated, body = invariance_body,
                        timeout = 1200, mc.cores = cores),
  noise = by_method(noise_body, timeout = 3600),
  datatype = by_method(datatype_body, timeout = 2400),
  null = {
    plan <- null_plan(utils::read.csv(file.path(out_dir, "runtime.csv")),
                      as.numeric(Sys.getenv("NULL_BUDGET", "900")))
    message(nrow(plan), " tasks, about ",
            round(sum(plan$seconds * plan$reps) / 3600, 1), " CPU hours")
    if (nzchar(Sys.getenv("NULL_DRY_RUN"))) {
      print(plan, row.names = FALSE, max = 1e5)
      quit("no")
    }
    shard <- as.integer(strsplit(Sys.getenv("MEASURE_SHARD"), "/")[[1]])
    if (length(shard)) {
      stopifnot(length(shard) == 2L, nzchar(Sys.getenv("MEASURE_RESUME")))
      plan <- plan[(seq_len(nrow(plan)) - 1L) %% shard[2] == shard[1] - 1L, ]
    }
    mclapply(seq_len(nrow(plan)), function(i) {
      p <- plan[i, ]
      resumed(paste("null", p$method, p$setting, p$regime, p$n), function() {
        run_isolated(p$method, null_body, timeout = 14400,
                     extra = list(setting = p$setting, regime = p$regime,
                                  n = p$n, reps = p$reps))
      })
    }, mc.cores = cores, mc.preschedule = FALSE)
  },
  runtime = {
    # A length is attempted only when the previous one finished in under
    # ten seconds: at least linear scaling puts the next one past the cap,
    # and for the O(n^2) engines past the machine's memory first.
    cells <- list()
    lib <- runtime_lib()
    for (m in methods) {
      for (n in c(1000, 10000, 100000, 1e6)) {
        cell <- runtime_cell(m, n, lib, timeout = if (n >= 1e6) 300 else 120)
        cells[[length(cells) + 1]] <- cell
        message(sprintf("%-12s n=%-7d %s %s", m, n, cell$status,
                        format(cell$seconds, digits = 3)))
        if (cell$status != "ok" || !is.finite(cell$seconds) ||
            cell$seconds >= 10) break
      }
    }
    cells
  },
  stop("unknown part: ", part)
)
# bind_rows(), not rbind(): an engine whose subprocess failed returns a
# two-column error row, and rbind() refused to stack it with the rest.
if (nzchar(Sys.getenv("MEASURE_SHARD"))) quit("no")
tab <- dplyr::bind_rows(lapply(result, function(r) {
  if (is.data.frame(r)) r else NULL
}))
out_name <- paste0(part, if (nzchar(only)) "_subset" else "", ".csv")
utils::write.csv(tab, file.path(out_dir, out_name), row.names = FALSE)
message("wrote ", nrow(tab), " rows for ", part, " in ",
        format(difftime(Sys.time(), t_start, units = "mins"), digits = 3))
