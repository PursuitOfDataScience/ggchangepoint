# What every engine answers on six fixed series.
#
#   Rscript data-raw/engine_answers.R write   # record the answers
#   Rscript data-raw/engine_answers.R check   # compare with the record
#
# The weekly all-engines job runs the check. The test suite fails when an
# engine stops working; this fails when a new release of one answers
# differently, and prints the answers side by side. After looking at such a
# change, accept it with `write` and commit the CSV.
#
# A difference at the same engine version is the platform's arithmetic, so it
# is printed and does not fail.
suppressMessages(library(ggchangepoint))
options(rgl.useNULL = TRUE)
file <- "data-raw/measurements/engine_answers.csv"

ar1 <- function(n, rho) as.numeric(stats::arima.sim(list(ar = rho), n))
set.seed(20270101)
series <- list(
  one_shift = rnorm(200, rep(c(0, 2), each = 100)),
  three_shifts = rnorm(240, rep(c(0, 3, 1, 4), each = 60)),
  spread = rnorm(200, 0, rep(c(1, 3), each = 100)),
  broken_line = c(seq(0, 10, length.out = 100), seq(10, 0, length.out = 100)) +
    rnorm(200, 0, 0.5),
  autocorrelated = ar1(200, 0.6),
  three_series = cbind(a = rnorm(120, rep(c(0, 2), each = 60)),
                       b = rnorm(120, rep(c(0, 2), each = 60)),
                       c = rnorm(120)))
networks <- t(vapply(1:60, function(i) {
  as.numeric(rbinom(25, 1, if (i <= 30) 0.2 else 0.7))
}, numeric(25)))

# The arguments a method cannot do without, and smaller searches for the slow.
needs <- list(ocd = list(thresh = c(11.6, 179.5, 54.9)),
              mcp = list(iter = 2000, adapt = 500),
              network = list(n_intervals = 20, n_perm = 5),
              fabisearch = list(n_runs = 2, n_reps = 5))

answers <- function() {
  reg <- as.data.frame(cpt_methods())
  reg <- reg[reg$status == "available" & reg$installed, ]
  # hdreg detects on a regression and needs its response; fcov takes minutes.
  reg <- reg[!reg$method %in% c("hdreg", "fcov"), ]
  one <- function(i) {
    m <- reg$method[i]
    own <- if (reg$univariate[i]) names(series)[1:5] else "three_series"
    rows <- lapply(own, function(s) {
      x <- if (m == "network") networks else series[[s]]
      if (m == "fabisearch") x <- abs(x) + 0.1
      args <- c(list(x, m), needs[[m]])
      wrapper <- tryCatch(
        getExportedValue("ggchangepoint", paste0(m, "_wrapper")),
        error = function(e) NULL)
      if (is.function(wrapper) && "seed" %in% names(formals(wrapper))) {
        args$seed <- 1
      }
      set.seed(1)
      cp <- tryCatch(
        suppressWarnings(suppressMessages(
          do.call(cpt_detect, args)$changepoints$cp)),
        error = function(e) "error")
      data.frame(method = m, series = s, engine = reg$engine[i],
                 version = as.character(utils::packageVersion(reg$engine[i])),
                 changepoints = paste(cp, collapse = " "))
    })
    do.call(rbind, rows)
  }
  cores <- as.integer(Sys.getenv("MEASURE_CORES", "2"))
  do.call(rbind, parallel::mclapply(seq_len(nrow(reg)), one, mc.cores = cores,
                                    mc.preschedule = FALSE))
}

now <- answers()
if (identical(commandArgs(TRUE)[1], "write")) {
  now <- now[order(now$method, match(now$series, names(series))), ]
  utils::write.csv(now, file, row.names = FALSE)
  cat("wrote", nrow(now), "answers of", length(unique(now$method)),
      "methods\n")
} else {
  then <- utils::read.csv(file, colClasses = "character")
  both <- merge(then, now, by = c("method", "series"),
                suffixes = c("_then", "_now"))
  near <- mapply(function(a, b) {
    if (identical(a, b)) return(TRUE)
    p <- suppressWarnings(as.integer(strsplit(a, " ")[[1]]))
    q <- suppressWarnings(as.integer(strsplit(b, " ")[[1]]))
    length(p) == length(q) && !anyNA(c(p, q)) && all(abs(p - q) <= 1)
  }, both$changepoints_then, both$changepoints_now)
  moved <- both[!near, ]
  upstream <- moved$version_then != moved$version_now &
    moved$engine_now != "ggchangepoint"
  show <- function(d) {
    for (i in seq_len(nrow(d))) {
      cat(d$method[i], " on ", d$series[i], "\n  ", d$engine_now[i], " ",
          d$version_then[i], ": ", d$changepoints_then[i], "\n  ",
          d$engine_now[i], " ", d$version_now[i], ": ",
          d$changepoints_now[i], "\n", sep = "")
    }
  }
  cat(nrow(both), "answers compared,", nrow(moved), "differ\n")
  new <- now[!now$method %in% then$method, ]
  if (nrow(new)) {
    cat("No record yet; add these lines to", file, "\n")
    utils::write.table(new, sep = ",", row.names = FALSE, col.names = FALSE,
                       qmethod = "double")
  }
  gone <- setdiff(then$method, now$method)
  if (length(gone)) cat("Not installed here:", paste(gone, collapse = ", "),
                        "\n")
  if (any(!upstream)) {
    cat("\nSame engine version, another platform:\n")
    show(moved[!upstream, ])
  }
  if (any(upstream)) {
    cat("\nChanged by an upstream release:\n")
    show(moved[upstream, ])
    stop(sum(upstream), " answers changed with a new engine release")
  }
}
