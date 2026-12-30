# ---------------------------------------------------------------------------
# Theme L: communication -- the last mile.
#
# "Changepoint at index 147" is not a finding. "Changepoint at 2020-03-11,
# matching the WHO pandemic declaration" is. And the changepoints that match
# nothing are where the interesting analysis starts, so the three-way output
# (matched / unexplained / undetected) is the point of the function, not a
# by-product of it.
# ---------------------------------------------------------------------------

#' Match detected changepoints to known events
#'
#' Joins a table of real-world events to a detection result and reports
#' every outcome: changepoints an event explains, changepoints no event
#' explains, events no changepoint found, and events that lie outside the
#' series. Matching reuses the same rule as \code{\link{cpt_metrics}()}: one
#' event to one changepoint, as many pairs within \code{tolerance} as
#' possible, and of those the closest. When two events are equally close,
#' the one just after the changepoint is taken, because \code{cp} is the
#' last observation \emph{before} the change.
#'
#' @param object A \code{ggcpt} object.
#' @param events A data frame of events with a location column and a label
#'   column. The location may be on the position scale or, when the result
#'   carries a time index, on the index scale (dates, say); which one is
#'   detected automatically from the column's type. A \code{Date} column is
#'   accepted for a \code{POSIXct} index and the other way round (a date is
#'   the start of that day in the index's time zone); dates for a result
#'   without a time index are an error. An event whose location cannot be
#'   read at all (a missing value, text that is not a number, or a date
#'   string against a \code{Date} index) is left out of every outcome, with
#'   a warning that names it.
#' @param location Name of the location column. Defaults to the first column
#'   whose type matches the result's index, else the first date or time
#'   column, else the first numeric one.
#' @param label Name of the label column. Defaults to the first character or
#'   factor column.
#' @param tolerance Matching window in positions. Defaults to \code{5}.
#'
#' @return A \code{ggcpt_events} object: a list with
#'   \describe{
#'     \item{\code{matched}}{one row per matched pair: \code{cp},
#'       \code{event}, \code{event_value} (the event's own location, on
#'       the index scale when it was given as one), \code{event_position}
#'       (that location as a position in the series) and \code{distance}.}
#'     \item{\code{unexplained}}{detected changepoints with no event
#'       (\code{cp}).}
#'     \item{\code{undetected}}{events with no changepoint
#'       (\code{event}, \code{event_value}, \code{event_position}).}
#'     \item{\code{outside}}{events before the first observation, or a full
#'       step or more after the last, in the same columns with
#'       \code{event_position} \code{NA}. They are neither detected nor
#'       missed: the series has nothing to say about them.}
#'   }
#'   \code{matched} and \code{unexplained} carry \code{cp_index}, the
#'   changepoint on the original scale, when (and only when) the result
#'   carries a time index, so \code{"cp_index" \%in\% names(x)} is the
#'   test for it.
#'
#'   \code{tidy()} flattens those slots into \strong{one} table with
#'   a \code{status} column and one row per pair, unexplained changepoint
#'   and unmatched event. The values are
#'   \code{"matched"} (a pair: both \code{cp} and \code{event} filled,
#'   with \code{distance}), \code{"unexplained_changepoint"} (a
#'   changepoint with no event: \code{cp} filled, \code{event} and
#'   \code{distance} \code{NA}), \code{"undetected_event"} (an event
#'   with no changepoint: \code{event} and \code{position} filled,
#'   \code{cp} and \code{distance} \code{NA}) and
#'   \code{"event_outside_series"} (\code{position} \code{NA} as well).
#'   The event's own location is in \code{event_value}, and
#'   \code{cp_index} is there whenever the result has an index.
#'
#'   \strong{Filter on \code{status}, not on \code{is.na(cp)}.} An
#'   \code{"unexplained_changepoint"} row has a non-missing \code{cp}, so
#'   \code{subset(tidy(x), !is.na(cp))} returns the matched pairs
#'   \emph{and} the unexplained changepoints, which is the natural
#'   mistake to make, and it silently overstates how many changepoints an
#'   event explains.
#'   With \code{print()}, \code{tidy()} and \code{autoplot()}.
#' @seealso \code{\link{geom_cpt_event}()}, \code{\link{cpt_report}()}.
#' @export
#' @examples
#' set.seed(2026)
#' x <- c(rnorm(60), rnorm(60, 4))
#' dates <- as.Date("2020-01-01") + 0:119
#' fit <- cpt_detect(x, method = "pelt", index = dates)
#' events <- data.frame(when = as.Date(c("2020-03-01", "2020-04-15")),
#'                      what = c("policy change", "supply shock"))
#' cpt_annotate_events(fit, events)
cpt_annotate_events <- function(object, events, location = NULL,
                                label = NULL, tolerance = 5) {
  if (!is_ggcpt(object)) {
    cpt_abort("`object` must be a ggcpt object.", class = "bad_argument")
  }
  events <- as.data.frame(events)
  if (nrow(events) == 0) {
    cpt_abort("`events` has no rows.", class = "bad_argument")
  }
  validate_scalar(tolerance, "tolerance", min = 0)

  idx <- object$index
  n <- nrow(object$data)

  # Column names, one each: a number or a vector reached `%in%` and `[[`
  # as base R's "the condition has length > 1" or "subscript out of
  # bounds".
  for (a in c("location", "label")) {
    v <- get(a)
    if (!is.null(v) && !(is.character(v) && length(v) == 1L && !is.na(v))) {
      cpt_abort("`", a, "` must be the name of one column of `events`.",
                class = "bad_argument")
    }
  }
  if (is.null(location)) {
    location <- guess_event_column(events, idx)
  }
  if (!location %in% names(events)) {
    cpt_abort("`location = \"", location, "\"` is not a column of `events` ",
              "(columns: ", paste(names(events), collapse = ", "), ").",
              class = "bad_argument")
  }
  if (is.null(label)) {
    cand <- names(events)[vapply(events, function(v) {
      is.character(v) || is.factor(v)
    }, logical(1))]
    if (length(cand) == 0) {
      events$.label <- paste0("event ", seq_len(nrow(events)))
      label <- ".label"
    } else {
      label <- cand[1]
    }
  }
  if (!label %in% names(events)) {
    cpt_abort("`label = \"", label, "\"` is not a column of `events` ",
              "(columns: ", paste(names(events), collapse = ", "), ").",
              class = "bad_argument")
  }

  raw <- events[[location]]
  # Two scales are possible: positions, or the result's own index. Deciding
  # by class rather than by magnitude means a Date column is never read as a
  # position, and a position column is never re-looked-up in a Date index.
  placed <- event_time_class(raw, idx, location)
  on_index <- !is.null(idx) && identical(class(placed)[1], class(idx)[1]) &&
    !is.numeric(idx)
  if (!on_index && !is.null(idx) && is.numeric(idx) && is.numeric(raw) &&
      (min(raw, na.rm = TRUE) < 1 || max(raw, na.rm = TRUE) > n)) {
    # A numeric index whose events fall outside 1..n can only be on the
    # index scale.
    on_index <- TRUE
  } else if (!on_index && !is.null(idx) && is.numeric(idx) &&
             is.numeric(raw) && !identical(as.numeric(idx),
                                           as.numeric(seq_len(n)))) {
    # ...and one whose events fall INSIDE 1..n is ambiguous: the class test
    # above cannot separate "row 40" from "the index value 40" when the
    # index is itself numeric and overlaps the positions. The heuristic
    # reads them as positions, which is the documented default, but it is a
    # guess -- so say which reading was used rather than leaving the caller
    # to infer it from the answer.
    cpt_warn("`", location, "` is numeric and so is the result's index, and ",
             "the values fall inside 1..", n, ", so they are read as ROW ",
             "POSITIONS. If they are index values, look them up first, e.g. ",
             "`events$", location, " <- match(events$", location,
             ", fit$data$index_value)`.", class = "warning")
  }
  if (on_index && !is_numeric_like_index(idx)) {
    # A character index is explicitly supported (see check_index_usable()),
    # and a character events column matches it on class -- but the nearest-
    # value lookup below is arithmetic. `as.numeric("Q1 2020")` is NA, so
    # every position came back NA (with one unsuppressed "NAs introduced by
    # coercion" warning per event), the events table was then emptied by the
    # is.na() filter, and the function reported zero matched events, zero
    # undetected events, and every changepoint unexplained. A label scale
    # has no nearest -- it has an exact position or none.
    event_pos <- as.integer(match(as.character(raw), as.character(idx)))
    off <- rep(FALSE, length(event_pos))
  } else if (on_index) {
    at <- as.numeric(idx)
    val <- as.numeric(placed)
    # An event before the first observation or more than one step after the
    # last is not on this series. It used to be moved to the nearest end,
    # so an event five years before the data began sat on position 1 and
    # "explained" a changepoint at 5.
    step <- if (n > 1L) stats::median(diff(at)) else 0
    off <- !is.na(val) & (val < at[1] | val > at[n] + step |
                            (step > 0 & val == at[n] + step))
    event_pos <- vapply(val, function(v) {
      if (is.na(v)) NA_integer_ else as.integer(which.min(abs(at - v)))
    }, integer(1))
  } else {
    # suppressWarnings(): text that is not a number is reported below with
    # the events it belongs to, not as base R's bare "NAs introduced by
    # coercion".
    num <- round(suppressWarnings(as.numeric(raw)))
    off <- !is.na(num) & (num < 1 | num > n)
    num[off] <- NA
    event_pos <- as.integer(num)
  }
  event_pos[off] <- NA_integer_

  ev <- tibble::tibble(
    event = as.character(events[[label]]),
    event_value = raw,
    event_position = event_pos
  )
  # An event that cannot be placed used to vanish here without a word, so
  # it was in none of the three outcomes this function exists to report:
  # not matched, not undetected, simply gone. Measured on a Date-indexed
  # fit given `when = c("2020-03-01", "2020-04-15")` as text, both events
  # disappeared and the result read "0 events with no changepoint", with
  # only base R's coercion warning to go on.
  outside <- ev[off, , drop = FALSE]
  lost <- is.na(ev$event_position) & !off
  if (any(lost)) {
    why <- if (all(is.na(raw[lost]))) {
      "their location is missing"
    } else if (!is.null(idx) && is.character(raw) && !is.character(idx)) {
      paste0("`", location, "` is text while the result's index is a ",
             class(idx)[1], "; convert it first, e.g. with as.Date()")
    } else if (on_index) {
      "their location matches no value of the result's index"
    } else {
      "their location is not a position in the series"
    }
    cpt_warn(sum(lost), " of ", nrow(ev), " event(s) could not be placed ",
             "on the series and are left out of every outcome (",
             paste(utils::head(ev$event[lost], 3), collapse = ", "),
             if (sum(lost) > 3) ", ..." else "", "): ", why, ".",
             class = "dropped_input")
  }
  ev <- ev[!lost & !off, , drop = FALSE]

  cp <- object$changepoints$cp
  # Match on event ROW, not on event position.
  #
  # match_changepoints() matches per element of `truth`, so two events at
  # the same position are two separately-claimable slots and two
  # changepoints could each take one -- correct. Recovering the row
  # afterwards by value lookup (`which(ev$event_position == m$truth[i])[1]`)
  # was not: both matched rows reported the FIRST event's label, and the
  # second event never appeared. It did not appear in `undetected` either,
  # because that excluded by position and the position was present, so
  # `%in%` removed both rows. The second event was neither matched nor
  # undetected: it vanished, from a function whose stated purpose is to
  # report both.
  #
  # Measured before the fix: two events at one changepoint went in, one row
  # came out, and only the first label was in it. Two events sharing a
  # position is not exotic -- two announcements in one week of a weekly
  # series, or any two that round to the same index in a monthly one.
  ev_rows <- seq_len(nrow(ev))
  # Nearest first, and a tie goes to the event just after the changepoint:
  # `cp` is the last observation of the old regime, so the first new one is
  # where a change that takes effect on its date shows.
  m <- match_locations(cp, ev$event_position, tolerance, lean = 0.25)
  m <- data.frame(pred = as.integer(cp[m$pred]), row = m$truth)

  # `cp_index` is present only when the result carries a time index --
  # the same rule attach_index() uses for `$changepoints` and
  # cpt_confint() for its bounds, so `"cp_index" %in% names(x)` is the
  # test everywhere. It used to be added unconditionally and filled with a
  # bare `NA`, which made the column a *logical* on an unindexed fit and a
  # Date on an indexed one, and left a mystery all-NA column in the way.
  with_index <- function(tbl, positions) {
    if (is.null(idx)) return(tbl)
    tbl$cp_index <- idx[positions]
    tbl[, c("cp", "cp_index", setdiff(names(tbl), c("cp", "cp_index"))),
        drop = FALSE]
  }

  matched <- if (nrow(m) > 0) {
    rows <- lapply(seq_len(nrow(m)), function(i) {
      j <- m$row[i]
      tibble::tibble(cp = as.integer(m$pred[i]),
                     event = ev$event[j],
                     event_value = ev$event_value[j],
                     event_position = as.integer(ev$event_position[j]),
                     distance = as.integer(abs(m$pred[i] -
                                               ev$event_position[j])))
    })
    with_index(do.call(rbind, rows), as.integer(m$pred))
  } else {
    with_index(
      tibble::tibble(cp = integer(), event = character(),
                     event_value = ev$event_value[0],
                     event_position = integer(), distance = integer()),
      integer(0))
  }

  unexplained_cp <- setdiff(cp, matched$cp)
  unexplained <- with_index(
    tibble::tibble(cp = as.integer(unexplained_cp)),
    as.integer(unexplained_cp))
  # By row identity, not by position: an event sharing a position with a
  # matched one is still undetected if nothing claimed *it*.
  undetected <- ev[setdiff(ev_rows, m$row), , drop = FALSE]

  structure(
    list(matched = matched, unexplained = unexplained,
         undetected = undetected, outside = outside, object = object,
         tolerance = tolerance, on_index = on_index),
    class = "ggcpt_events"
  )
}

# Internal: the events' location column on the clock of the result's index.
# Dates and times are different classes with different units (days against
# seconds), so a Date column against a POSIXct index failed the class test
# and as.numeric() then read 2020-03-01 as row 18,322 of the series. A date
# means the start of that day in the index's own time zone.
#' @noRd
event_time_class <- function(raw, idx, location) {
  is_time <- function(v) inherits(v, c("Date", "POSIXct", "POSIXlt",
                                       "yearmon", "yearqtr"))
  if (!is_time(raw)) return(raw)
  if (is.null(idx) || !is_time(idx)) {
    cpt_abort("`", location, "` holds ", class(raw)[1], " values and the ",
              "result ", if (is.null(idx)) "carries no time index" else
                paste0("has a ", class(idx)[1], " index"),
              ", so the events cannot be placed on it. Detect with ",
              "`index =` (the dates of the observations), or give the ",
              "events as positions.", class = "bad_argument")
  }
  if (identical(class(raw)[1], class(idx)[1])) return(raw)
  if (inherits(idx, "POSIXct")) {
    tz <- attr(idx, "tzone")[1] %||% ""
    return(if (inherits(raw, "POSIXt")) as.POSIXct(raw) else
      as.POSIXct(format(as.Date(raw)), tz = tz))
  }
  if (inherits(idx, "Date")) {
    tz <- attr(raw, "tzone")[1] %||% ""
    return(if (inherits(raw, "POSIXt")) as.Date(raw, tz = tz) else
      as.Date(raw))
  }
  if (inherits(idx, "yearmon")) return(zoo::as.yearmon(raw))
  if (inherits(idx, "yearqtr")) return(zoo::as.yearqtr(raw))
  raw
}

# Internal: can this index be subtracted? Date/POSIXct/difftime and any
# numeric index answer "nearest" meaningfully; a character or factor index
# does not, and as.numeric() on one is silently all-NA.
#' @noRd
is_numeric_like_index <- function(idx) {
  is.numeric(idx) || inherits(idx, c("Date", "POSIXct", "POSIXlt", "difftime",
                                     "yearmon", "yearqtr"))
}

# Internal: pick the events column holding the location. A column of the
# same class as the result's index wins, then any date or time column when
# the index is one; otherwise the first numeric one.
#' @noRd
guess_event_column <- function(events, idx) {
  if (!is.null(idx)) {
    same <- names(events)[vapply(events, function(v) {
      identical(class(v)[1], class(idx)[1])
    }, logical(1))]
    if (length(same) > 0) return(same[1])
  }
  times <- names(events)[vapply(events, inherits, logical(1),
                                c("Date", "POSIXct", "POSIXlt", "yearmon",
                                  "yearqtr"))]
  if (length(times) > 0) return(times[1])
  num <- names(events)[vapply(events, is.numeric, logical(1))]
  if (length(num) == 0) {
    cpt_abort("Could not find a location column in `events`: none is numeric ",
               "or ", "matches the result's index type. Name it with ",
               "`location =`.", class = "bad_argument")
  }
  num[1]
}

#' @rdname cpt_annotate_events
#' @param x A \code{ggcpt_events} object.
#' @param ... Ignored.
#' @export
print.ggcpt_events <- function(x, ...) {
  cat("ggcpt_events (tolerance ", x$tolerance, " position(s))\n", sep = "")
  cat("  Changepoints explained by an event: ", nrow(x$matched), "\n",
      sep = "")
  cat("  Changepoints with no event:         ", nrow(x$unexplained), "\n",
      sep = "")
  cat("  Events with no changepoint:         ", nrow(x$undetected), "\n",
      sep = "")
  # `$outside` is new in 0.9.0, so an object saved before it has none.
  n_out <- NROW(x$outside)
  if (n_out > 0) {
    cat("  Events outside the series:          ", n_out, " (",
        paste(utils::head(x$outside$event, 3), collapse = ", "),
        if (n_out > 3) ", ...", ")\n", sep = "")
  }
  if (nrow(x$matched) > 0) {
    cat("\nMatched:\n")
    print(x$matched, n = 10)
  }
  if (nrow(x$unexplained) > 0) {
    cat("\nUnexplained changepoints (where the interesting analysis ",
        "starts):\n", sep = "")
    print(x$unexplained, n = 10)
  }
  if (nrow(x$undetected) > 0) {
    cat("\nEvents the detector did not find:\n")
    print(x$undetected[, c("event", "event_value", "event_position")], n = 10)
  }
  invisible(x)
}

#' @rdname cpt_annotate_events
#' @export
tidy.ggcpt_events <- function(x, ...) {
  idx <- x$object$index
  one <- function(status, cp, event, value, position, distance) {
    k <- max(length(cp), length(event))
    if (!k) return(NULL)
    out <- tibble::tibble(status = rep(status, k), cp = cp %||% NA_integer_)
    if (!is.null(idx)) {
      out$cp_index <- if (is.null(cp)) rep(idx[NA_integer_], k) else idx[cp]
    }
    out$event <- event %||% NA_character_
    out$event_value <- value %||% rep(x$undetected$event_value[NA_integer_], k)
    out$position <- position
    out$distance <- distance %||% NA_integer_
    out
  }
  rows <- list(
    one("matched", x$matched$cp, x$matched$event, x$matched$event_value,
        x$matched$event_position, x$matched$distance),
    one("unexplained_changepoint", x$unexplained$cp, NULL, NULL,
        x$unexplained$cp, NULL),
    one("undetected_event", NULL, x$undetected$event,
        x$undetected$event_value, x$undetected$event_position, NULL),
    if (NROW(x$outside)) {
      one("event_outside_series", NULL, x$outside$event,
          x$outside$event_value, rep(NA_integer_, nrow(x$outside)), NULL)
    }
  )
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) {
    out <- tibble::tibble(status = character(), cp = integer(),
                          event = character(),
                          event_value = x$undetected$event_value[0],
                          position = integer(), distance = integer())
    if (!is.null(idx)) {
      out <- tibble::add_column(out, cp_index = idx[0], .after = "cp")
    }
    return(out)
  }
  do.call(rbind, rows)
}

#' @rdname cpt_annotate_events
#' @param object A \code{ggcpt_events} object (for \code{autoplot()}).
#' @param repel Use \pkg{ggrepel} for the event labels? Defaults to
#'   \code{TRUE} when it is installed.
#' @export
autoplot.ggcpt_events <- function(object, repel = NULL, ...) {
  fit <- object$object
  idx_vals <- plot_index(fit)
  p <- autoplot.ggcpt(fit, ...)

  ev <- rbind(
    if (nrow(object$matched) > 0) {
      tibble::tibble(pos = object$matched$event_position,
                     label = object$matched$event, status = "matched")
    },
    if (nrow(object$undetected) > 0) {
      tibble::tibble(pos = object$undetected$event_position,
                     label = object$undetected$event,
                     status = "undetected")
    }
  )
  if (is.null(ev) || nrow(ev) == 0) return(p)
  ev$x <- idx_vals[ev$pos]
  ev$y <- min(fit$data$value, na.rm = TRUE)

  has_ggrepel <- requireNamespace("ggrepel", quietly = TRUE)
  if (is.null(repel)) repel <- has_ggrepel

  p +
    ggplot2::geom_vline(data = ev,
                        ggplot2::aes(xintercept = x, linetype = status),
                        colour = "grey30") +
    # inherit.aes = FALSE: the event frame has its own columns, and the
    # series plot maps `raw_value`, which is not one of them.
    (if (isTRUE(repel) && has_ggrepel) {
      ggrepel::geom_text_repel(data = ev,
                               ggplot2::aes(x = x, y = y, label = label),
                               inherit.aes = FALSE, size = 3,
                               colour = "grey20", direction = "y",
                               na.rm = TRUE)
    } else {
      ggplot2::geom_text(data = ev,
                         ggplot2::aes(x = x, y = y, label = label),
                         inherit.aes = FALSE, size = 3, colour = "grey20",
                         angle = 90, hjust = 0, vjust = -0.4, na.rm = TRUE)
    }) +
    ggplot2::scale_linetype_manual(values = c(matched = "dotted",
                                              undetected = "longdash"),
                                   name = "Event") +
    ggplot2::labs(subtitle = paste0(nrow(object$unexplained),
                                    " changepoint(s) unexplained, ",
                                    nrow(object$undetected),
                                    " event(s) undetected",
                                    if (NROW(object$outside)) {
                                      paste0(", ", nrow(object$outside),
                                             " outside the series")
                                    }))
}

#' A reproducible report of a changepoint analysis
#'
#' Assembles everything a reader needs to judge a changepoint result into one
#' artifact: the method and its citation, the penalty, the number and
#' locations of the changepoints with intervals where available, the segment
#' table, stability and diagnostics if they were computed, and the session
#' information. Reproducibility and correct attribution in one call.
#'
#' @param object A \code{ggcpt} object.
#' @param format \code{"md"} (default, GitHub-flavoured markdown as a
#'   character vector), \code{"text"} (plain text), \code{"gt"} (a
#'   \pkg{gt} table of the changepoints, for a publication) or
#'   \code{"json"} (the whole result under \code{\link{as_json}()}'s
#'   versioned schema, for a pipeline rather than a reader).
#' @param file Optional path to write to. The report is returned invisibly
#'   when a file is written. Ignored for \code{format = "gt"}, which returns
#'   a table object rather than lines of text.
#' @param stability Optional \code{\link{cpt_stability}()} result to include.
#' @param events Optional \code{\link{cpt_annotate_events}()} result to
#'   include.
#' @param confint Include a \code{\link{cpt_confint}()} table? Defaults to
#'   \code{TRUE}, which uses the engine's own intervals when it has them and
#'   skips the section otherwise (rather than silently bootstrapping, which
#'   would be slow and unexpected inside a report).
#' @param session Include \code{sessionInfo()}? Defaults to \code{TRUE}.
#'
#' @return A character vector of report lines (or a \pkg{gt} table when
#'   \code{format = "gt"}).
#' @seealso \code{\link{cpt_gt}()}, \code{\link{cpt_cite}()}.
#' @export
#' @examples
#' set.seed(2026)
#' fit <- cpt_detect(c(rnorm(60), rnorm(60, 4)), method = "pelt")
#' cat(cpt_report(fit, session = FALSE), sep = "\n")
cpt_report <- function(object, format = c("md", "text", "gt", "json"),
                       file = NULL, stability = NULL, events = NULL,
                       confint = TRUE, session = TRUE) {
  if (!is_ggcpt(object)) {
    cpt_abort("`object` must be a ggcpt object.", class = "bad_argument")
  }
  format <- cpt_match_arg(format)
  validate_flag(confint, "confint")
  validate_flag(session, "session")
  # After the gt early return: `file` is documented as ignored for that
  # format, so validating it there would refuse a call the help page says is
  # fine.
  if (format == "gt") return(cpt_gt(object))
  validate_report_path(file)
  if (format == "json") {
    out <- as_json(object)
    if (!is.null(file)) {
      # The same checks as the other formats: `file = ""` or a directory
      # reached writeLines() unexamined.
      validate_report_path(file)
      writeLines(out, file)
      return(invisible(out))
    }
    return(out)
  }

  h <- function(txt, lvl = 2) {
    if (format == "md") paste0(strrep("#", lvl), " ", txt) else toupper(txt)
  }
  bullet <- function(txt) if (format == "md") paste0("- ", txt) else paste0("  ", txt)
  fenced <- function(lines) {
    if (format == "md") c("```", lines, "```") else lines
  }

  g <- glance.ggcpt(object)
  out <- c(
    h("Changepoint analysis report", 1),
    "",
    bullet(paste0("Method: `", object$method, "`",
                  if (isTRUE(object$registered)) " (user-registered)" else "")),
    bullet(paste0("Change in: ", object$change_in)),
    bullet(paste0("Penalty: ", format_penalty(object$penalty))),
    bullet(paste0("Series length: ", g$n)),
    bullet(paste0("Changepoints found: ", g$n_changepoints)),
    if (!is.null(object$index)) {
      bullet(paste0("Index: ", format_index_range(object$index)))
    },
    if (is.finite(g$runtime)) {
      bullet(paste0("Detection runtime: ", format(g$runtime, digits = 3),
                    " s"))
    },
    ""
  )

  out <- c(out, h("Changepoints"), "",
           fenced(utils::capture.output(print(object$changepoints,
                                              n = 50))), "")

  if (!is.null(object$regions)) {
    anomalous <- identical(object$region_kind, "anomaly")
    out <- c(out, h(if (anomalous) "Anomalous windows" else
      "Significance regions"), "",
             if (anomalous) {
               paste0("Each window is a stretch that differs from the ",
                      "baseline; it starts and ends at a changepoint.")
             } else {
               paste0("Each region contains at least one changepoint",
                      if (!is.null(object$region_level)) {
                        paste0(" at global level ",
                               format(object$region_level))
                      } else "", ".")
             },
             "",
             fenced(utils::capture.output(print(cpt_regions(object),
                                                n = 50))), "")
  }

  if (isTRUE(confint) &&
      all(c("ci_lower", "ci_upper") %in% names(object$changepoints))) {
    ci <- cpt_confint(object, method = "native")
    out <- c(out, h("Location intervals"), "",
             fenced(utils::capture.output(print(ci, n = 50))), "")
  }

  out <- c(out, h("Segments"), "",
           fenced(utils::capture.output(print(object$segments, n = 50))), "")

  # Where a reader decides whether to believe the count: next to it.
  assumptions <- tryCatch(cpt_assumptions(object), error = function(e) NULL)
  if (!is.null(assumptions)) {
    out <- c(out, h("Assumptions"), "",
             fenced(utils::capture.output(print(assumptions))), "")
  }

  if (!is.null(stability)) {
    if (!inherits(stability, "ggcpt_stability")) {
      cpt_abort("`stability` must be a cpt_stability() result.",
                class = "bad_argument")
    }
    out <- c(out, h("Stability"), "",
             fenced(utils::capture.output(print(stability))), "")
  }
  if (!is.null(events)) {
    if (!inherits(events, "ggcpt_events")) {
      cpt_abort("`events` must be a cpt_annotate_events() result.",
                class = "bad_argument")
    }
    out <- c(out, h("Events"), "",
             fenced(utils::capture.output(print(events))), "")
  }

  ref <- tryCatch(utils::capture.output(cpt_cite(object)),
                  error = function(e) NULL)
  if (!is.null(ref)) {
    out <- c(out, h("Citation"), "", ref, "")
  }
  out <- c(out, h("Reproducibility"), "",
           fenced(c("Call:", if (is.null(object$call)) {
             "(not recorded)"
           } else {
             utils::capture.output(print(object$call))
           })), "",
           archive_note(object), "")
  if (isTRUE(session)) {
    out <- c(out,
             fenced(utils::capture.output(print(utils::sessionInfo()))), "")
  }

  # `c()` has already dropped the NULLs the conditional lines produce, so
  # this only flattens.
  out <- as.character(unlist(out))
  if (!is.null(file)) {
    writeLines(out, file)
    return(invisible(out))
  }
  out
}

# Internal: how to keep this result. A report is where nobody wants the
# engine's scratch space retained (§223.2), and everything else in a ggcpt
# object is plain data that loads in a bare R session.
#' @noRd
archive_note <- function(object) {
  base <- paste0("The changepoints, the series and the metadata are plain ",
                 "data: a saved result reads back in any R session with no ",
                 "packages installed, and cpt_export() writes JSON or CSV ",
                 "for other languages.")
  if (is.null(object$fit)) return(base)
  size <- tryCatch(as.numeric(utils::object.size(object$fit)),
                   error = function(e) NA_real_)
  paste0(base, " Only `$fit`, the engine's own object",
         if (is.finite(size)) paste0(" (", format(round(size / 1024^2, 1)),
                                     " MB)") else "",
         ", needs the engine; drop it before saving with `fit$fit <- ",
         "NULL`, or refit with `keep_fit = FALSE`.")
}

# Internal: check the `file` path before building the report, so a bad path
# fails immediately rather than after all the work and in base R's words.
# writeLines() answers a missing directory or a directory path with "cannot
# open the connection", an NA with "'con' is not a connection", and a
# two-element vector with "invalid 'description' argument", and none of
# them names the argument. `file = ""` is worse than any of them: writeLines()
# sends the report to the console and no file appears, so the caller has a
# report they believe they saved.
#' @noRd
validate_report_path <- function(file) {
  if (is.null(file)) return(invisible(TRUE))
  if (!is.character(file) || length(file) != 1L || is.na(file) ||
      !nzchar(file)) {
    cpt_abort("`file` must be a single non-empty file path, or NULL to return ",
              "the report lines.", class = "bad_argument")
  }
  if (dir.exists(file)) {
    cpt_abort("`file` is a directory: ", file, ". Give the path of a file ",
               "inside it.", class = "bad_argument")
  }
  parent <- dirname(file)
  if (!dir.exists(parent)) {
    cpt_abort("The directory for `file` does not exist: ", parent,
              ". Create it first, e.g. dir.create(\"", parent, "\", recursive ",
               "= TRUE).", class = "bad_argument")
  }
  invisible(TRUE)
}

#' A publication-ready changepoint table
#'
#' Renders the changepoints of a result as a \pkg{gt} table, with the time
#' index, location intervals and segment levels formatted for a paper. Falls
#' back to a plain tibble, with a note, when \pkg{gt} is not installed.
#'
#' @param object A \code{ggcpt} object.
#' @param title,subtitle Table title and subtitle. Sensible defaults are
#'   derived from the result.
#' @param digits Digits for the numeric columns. Defaults to \code{3}.
#' @return A \pkg{gt} table, or a tibble when \pkg{gt} is unavailable.
#' @seealso \code{\link{cpt_report}()}.
#' @export
#' @examplesIf requireNamespace("gt", quietly = TRUE)
#' set.seed(2026)
#' cpt_gt(cpt_detect(c(rnorm(60), rnorm(60, 4)), method = "pelt"))
cpt_gt <- function(object, title = NULL, subtitle = NULL, digits = 3) {
  if (!is_ggcpt(object)) {
    cpt_abort("`object` must be a ggcpt object.", class = "bad_argument")
  }
  validate_scalar(digits, "digits", min = 0)
  cp <- object$changepoints
  seg <- object$segments

  tbl <- tibble::tibble(
    `#` = seq_len(nrow(cp)),
    Location = cp$cp
  )
  if ("cp_index" %in% names(cp)) tbl[["Time"]] <- cp$cp_index
  if (all(c("ci_lower", "ci_upper") %in% names(cp))) {
    tbl[["Interval"]] <- paste0("[", cp$ci_lower, ", ", cp$ci_upper, "]")
  }
  tbl[["Value at change"]] <- round(cp$cp_value, digits)
  if (nrow(seg) == nrow(cp) + 1L) {
    tbl[["Level before"]] <- round(seg$param_estimate[-nrow(seg)], digits)
    tbl[["Level after"]] <- round(seg$param_estimate[-1], digits)
    tbl[["Change"]] <- round(diff(seg$param_estimate), digits)
  }

  if (!requireNamespace("gt", quietly = TRUE)) {
    cpt_inform("Package 'gt' is not installed, so the plain tibble is ",
                "returned. ", "Install it with install.packages('gt') for a ",
                "formatted table.")
    return(tbl)
  }
  gt::tab_header(
    gt::gt(tbl),
    title = title %||% paste0("Changepoints (", object$method, ")"),
    subtitle = subtitle %||% paste0(
      nrow(cp), " changepoint(s) in ", object$change_in, " over ",
      nrow(object$data), " observations; penalty ",
      format_penalty(object$penalty)
    )
  )
}
