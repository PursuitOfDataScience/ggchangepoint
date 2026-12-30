# ---------------------------------------------------------------------------
# When did the change behind an alarm start? The alarm comes
# after the change, and because it chose when to stop looking, an interval
# computed as if the sample had been fixed does not cover. Saha and Ramdas
# (2026) give the set used here: a start is kept unless one of two tests of
# exchangeability, forwards from it and backwards from it, ever rejects.
# ---------------------------------------------------------------------------

# Internal: cpt_confint() for a monitor, one row per alarm.
#' @noRd
confint_monitor <- function(object, level, after = 50, alarm = NULL, ...) {
  if (...length()) {
    cpt_abort("For a monitor, cpt_confint() takes `level`, `after` and ",
              "`alarm`.", class = "bad_argument")
  }
  object <- upgrade_monitor(object)
  if (object$method == "ocd") {
    cpt_abort("cpt_confint() ranks the observations of one series, and an ",
              "`ocd` monitor watches ", object$state$p, ". Find the ",
              "changepoint in the series it has seen with a multivariate ",
              "method instead, such as cpt_detect(X, method = \"inspect\").",
              class = "capability_absent")
  }
  validate_scalar(after, "after", min = 0)
  al <- object$alarms
  rows <- seq_len(nrow(al))
  if (!is.null(alarm)) {
    if (!is.numeric(alarm) || anyNA(alarm) || !all(alarm %in% rows)) {
      cpt_abort("`alarm` must be row numbers of alarms(object), which has ",
                nrow(al), ".", class = "bad_argument")
    }
    rows <- as.integer(alarm)
  }
  runs <- monitor_runs(object)
  empty <- integer(0)
  profile <- list()
  out <- lapply(rows, function(i) {
    r <- runs[[i]]
    # To the end of the window after the alarm, or to where the next change
    # seems to have begun, whichever is first.
    stop_at <- min(al$time[i] + after, object$t,
                   if (i < nrow(al)) {
                     max(al$time[i], al$cp[i + 1L], na.rm = TRUE)
                   })
    run <- object$data[seq.int(r$start, stop_at)]
    n_cand <- al$time[i] - r$start + 1L
    s <- start_set(r$old, run, n_cand, alpha = 1 - level,
                   arl = object$state$arl %||% object$state$arl0 %||% Inf)
    at <- r$start - 1L + s$before
    profile[[length(profile) + 1L]] <<-
      tibble::tibble(alarm = al$time[i], position = as.integer(at),
                     p_value = s$p)
    keep <- which(s$p > 1 - level)
    if (!length(keep)) empty <<- c(empty, al$time[i])
    best <- if (length(keep)) keep[which.max(s$score[keep])] else NA_integer_
    tibble::tibble(alarm = al$time[i], cp = as.integer(at[best]),
                   ci_lower = if (length(keep)) as.integer(at[min(keep)]) else
                     NA_integer_,
                   ci_upper = if (length(keep)) as.integer(at[max(keep)]) else
                     NA_integer_,
                   level = level, source = "sequential",
                   set_size = length(keep),
                   n_after = as.integer(stop_at - al$time[i]))
  })
  out <- if (length(out)) do.call(rbind, out) else {
    tibble::tibble(alarm = integer(), cp = integer(), ci_lower = integer(),
                   ci_upper = integer(), level = numeric(),
                   source = character(), set_size = integer(),
                   n_after = integer())
  }
  if (length(empty)) {
    cpt_warn("No start of the change behind the alarm(s) at ",
             paste(utils::head(empty, 5), collapse = ", "), " is consistent ",
             "with one change between two exchangeable stretches at level ",
             format(level), ", so the set is empty and the bounds are NA. ",
             "That is evidence of a second change nearby, a trend, or ",
             "dependent noise, not a precise start.", class = "assumption")
  }
  if (!is.null(object$index)) {
    at <- function(i) object$index[ifelse(i >= 1L, i, NA_integer_)]
    out$alarm_index <- at(out$alarm)
    out$cp_index <- at(out$cp)
    out$ci_lower_index <- at(out$ci_lower)
    out$ci_upper_index <- at(out$ci_upper)
  }
  attr(out, "profile") <- if (length(profile)) do.call(rbind, profile)
  out
}

# Internal: for each alarm, where its run began and the observations known to
# be older than it: the baseline (and a warm-up) for the first, the window
# re-learned after the previous alarm for the others.
#' @noRd
monitor_runs <- function(object) {
  al <- object$alarms$time
  base <- object$baseline %||% numeric(0)
  relearn <- object$relearn
  warm <- if (object$self_start) {
    max(0L, max(relearn, 2L) - object$n_baseline)
  } else {
    0L
  }
  first <- list(start = warm + 1L, old = c(base, object$data[seq_len(warm)]))
  lapply(seq_along(al), function(i) {
    if (i == 1L || (relearn == 0L && !object$reset)) return(first)
    a <- al[i - 1L]
    list(start = a + relearn + 1L,
         old = if (relearn > 0L) object$data[a + seq_len(relearn)] else
           if (object$self_start) numeric(0) else base)
  })
}

# Internal: test every start. `old` are observations from before the run,
# `run` the run itself with what came after the alarm; candidate `b` says the
# first `b` observations of the run are old ones too, for b = 0 to
# `n_cand - 1`.
#
# If `b` is right, the observations after it are exchangeable, and so are
# the ones before it. Each half is tested by betting: going outwards from
# the candidate, an observation's rank among those already passed is uniform
# and independent of the earlier ranks, so 1 + e (p - 1/2) has mean one for
# any |e| <= 2, and the running product is a test martingale, which exceeds c
# with probability at most 1 / c at any time (Ville). The bet `e` is mixed
# over a grid, moving to a new one with probability `move` at each step, so
# an order that starts late is still found.
#
# Two tests, so each may use half of alpha. And the alarm is known not to
# have come before the change, an event of probability at least
# (1 - 1 / arl)^b, by which alpha is multiplied (Saha and Ramdas 2026).
# `reach` bounds the cost: a candidate is tested on that many observations
# either side, which is valid for any fixed number.
#' @noRd
start_set <- function(old, run, n_cand, alpha, arl, reach = 2000L,
                      bets = c(-1.8, -1, 0, 1, 1.8), move = 0.02) {
  w <- c(old, run)
  m <- length(old)
  n <- length(w)
  cand <- m + seq_len(n_cand) - 1L
  K <- length(bets)
  bet <- function(state, p, i) {
    state$each[i, ] <- ((1 - move) * state$each[i, , drop = FALSE] +
                          move / K * state$total[i]) *
      (1 + outer(p - 0.5, bets))
    state$total[i] <- rowSums(state$each[i, , drop = FALSE])
    state$top[i] <- pmax(state$top[i], state$total[i])
    state
  }
  fresh <- list(each = matrix(1 / K, n_cand, K), total = rep(1, n_cand),
                top = rep(1, n_cand))
  below <- function(j, i) (w[i] < w[j]) + 0.5 * (w[i] == w[j])
  # Forwards: at observation j, candidates c < j within reach, whose new
  # stretch so far is c + 1 .. j.
  up <- fresh
  for (j in seq.int(m + 1L, n)) {
    from <- max(m, j - reach)
    to <- min(j - 1L, cand[n_cand])
    if (from > to) next
    less <- rev(cumsum(rev(below(j, seq.int(from + 1L, j)))))
    c_j <- seq.int(from, to)
    p <- less[seq_along(c_j)] / (j - c_j)
    up <- bet(up, p, c_j - m + 1L)
  }
  # Backwards: at observation j, candidates c >= j within reach, whose old
  # stretch so far is j .. c.
  down <- fresh
  for (j in rev(seq_len(cand[n_cand]))) {
    to <- min(cand[n_cand], j + reach - 1L)
    if (to < m) next
    less <- cumsum(below(j, seq.int(j, to)))
    c_j <- seq.int(max(j, m), to)
    p <- less[c_j - j + 1L] / (c_j - j + 1L)
    down <- bet(down, p, c_j - m + 1L)
  }
  before <- seq_len(n_cand) - 1L
  quiet <- if (is.finite(arl)) (1 - 1 / arl)^before else 1
  # The estimate: the two-sample statistic of each split.
  z <- cumsum(w - mean(w))
  left <- cand
  score <- ifelse(left > 0L, z[pmax(left, 1L)]^2 / (left * (n - left)), 0)
  list(before = before, p = pmin(1, 2 / (quiet * pmax(up$top, down$top))),
       score = score)
}
