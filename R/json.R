# ---------------------------------------------------------------------------
# Machine-readable output.
#
# A growing share of calls come from software (pipelines, reporting agents,
# tool-using models) that has to read print() output or reach into the
# object's internals. `as_json()` is the whole result under a documented,
# versioned schema, and the schema's field names are part of the package's
# stability contract: a pipeline that depends on them is not broken by a
# minor release. `cpt_export()` and `cpt_import()` make the round trip a
# collaborator in another language can use.
# ---------------------------------------------------------------------------

#' The version of the JSON schema `as_json()` writes
#'
#' Bumped in its minor part when a field is added (readers ignore fields
#' they do not know) and in its major part when a field changes meaning or
#' is removed, which the deprecation policy allows only at a major release.
#' @noRd
cpt_json_schema_version <- function() "1.1.0"

#' Convert a result to JSON
#'
#' The whole result as JSON, under a documented and versioned schema, for
#' software that consumes changepoint results rather than a person reading
#' them.
#'
#' @param x A \code{ggcpt} object.
#' @param pretty Indent the output? Defaults to \code{TRUE}.
#' @param data Include the series itself (\code{index}, \code{value} and,
#'   where the engine supplied one, \code{fitted})? Defaults to \code{TRUE};
#'   without it the output is the answer alone, a few hundred bytes.
#' @param assumptions Include \code{\link{cpt_assumptions}()}? Defaults to
#'   \code{TRUE}.
#' @param digits Significant digits for numbers. Defaults to \code{NA},
#'   which writes each number with the digits it takes to read back the same
#'   number.
#' @param ... Ignored.
#' @return A single string of class \code{"json"}.
#'
#' @section Schema 1.1.0:
#' One object with these fields. Every field is always present; one that
#' does not apply is \code{null}, so a reader never has to test for a key.
#' Version 1.1.0 added \code{engine_args}, \code{regression},
#' \code{details}, \code{columns} and \code{data$index_number} to 1.0.0,
#' whose fields are unchanged.
#' \describe{
#'   \item{\code{schema}, \code{schema_version}}{\code{"ggchangepoint.ggcpt"}
#'     and the version, \code{"1.1.0"}.}
#'   \item{\code{method}, \code{engine}, \code{engine_version},
#'     \code{ggchangepoint_version}, \code{r_version}, \code{created}}{what
#'     produced the result, and when (ISO 8601).}
#'   \item{\code{change_in}, \code{family}}{what was detected, and the
#'     distribution family if one was asked for.}
#'   \item{\code{penalty}}{\code{{"type", "value"}}, and \code{"target"} and
#'     \code{"noise"} for a penalty from \code{\link{cpt_calibrate}()}.}
#'   \item{\code{engine_args}}{\code{{"values", "per_observation",
#'     "not_recovered"}}: the engine arguments the fit was made with, and
#'     the names of those that hold one value per observation or have no
#'     JSON form, which are not written. A value that is not a plain number,
#'     string, flag or array of them is \code{{"type", "value", "names",
#'     "dim"}}.}
#'   \item{\code{cp_convention}}{\code{"left"}: a changepoint is the last
#'     observation of its segment.}
#'   \item{\code{n}}{the series length.}
#'   \item{\code{index}}{\code{{"class", "label", "tz", "attributes"}} of
#'     the time index, or \code{null}. Dates are written as ISO 8601
#'     strings and timestamps with their offset; \code{tz} is a timestamp
#'     index's time zone (\code{null} otherwise). \code{attributes} is what
#'     rebuilds a \code{yearmon}, \code{yearweek} or \code{difftime} index
#'     from \code{data$index_number}.}
#'   \item{\code{changepoints}}{an array of objects, one per changepoint:
#'     \code{cp} (position) and \code{cp_value}, with \code{cp_index} when
#'     there is an index, and every engine-specific column
#'     (\code{ci_lower}, \code{ci_upper}, \code{posterior_prob}, ...).}
#'   \item{\code{segments}}{\code{seg_id}, \code{start}, \code{end},
#'     \code{n}, \code{param_estimate}.}
#'   \item{\code{regions}, \code{coefficients}, \code{constraints}}{the
#'     optional slots, as arrays of objects (or an object), or \code{null}.}
#'   \item{\code{columns}}{for each of those tables, the name and type of
#'     its columns, so a table without rows keeps them.}
#'   \item{\code{regression}}{for a fit with covariates: the formula as
#'     text, the names of its response and terms, the design matrix and the
#'     variables. Written with the data.}
#'   \item{\code{details}}{what else the engine reported: the level of the
#'     significance regions, thresholds used, the baseline anomalies are
#'     measured from, the run time.}
#'   \item{\code{diagnostics}}{\code{residual_dependence} (Ljung-Box
#'     \code{p_value}, \code{lag}, \code{acf1}), \code{na_omitted} and
#'     \code{expected_false_positives} where recorded.}
#'   \item{\code{assumptions}}{the \code{cpt_assumptions()} rows, or
#'     \code{null}.}
#'   \item{\code{call}}{the call that made the result, as text.}
#'   \item{\code{data}}{\code{{"index", "index_number", "value",
#'     "fitted", "coordinates"}} arrays, or \code{null}.
#'     \code{coordinates} is an object with one array per coordinate of a
#'     multivariate result (\code{null} for a single series), whose first is
#'     \code{value}. \code{index_number} is the number R stores for each
#'     entry of the index, where the text alone would not give it back.}
#' }
#' @seealso \code{\link{cpt_export}()} to write a file,
#'   \code{\link{cpt_import}()} to read one back,
#'   \code{\link{cpt_report}(format = "json")}.
#' @export
#' @family result class
#' @examplesIf requireNamespace("jsonlite", quietly = TRUE)
#' set.seed(1)
#' fit <- cpt_detect(c(rnorm(50), rnorm(50, 3)), method = "pelt")
#' cat(as_json(fit, data = FALSE))
as_json <- function(x, ...) {
  UseMethod("as_json")
}

#' @rdname as_json
#' @export
as_json.ggcpt <- function(x, pretty = TRUE, data = TRUE, assumptions = TRUE,
                          digits = NA, ...) {
  need_pkg("jsonlite")
  validate_flag(pretty, "pretty")
  validate_flag(data, "data")
  validate_flag(assumptions, "assumptions")
  payload <- json_payload(x, data = data, assumptions = assumptions)
  # `digits = NA` is jsonlite's 15 significant digits, which most doubles do
  # not survive: 123456.789 came back 3e-10 away. The numbers go in as marked
  # strings, spelt with as many digits as they need, and lose their quotes
  # afterwards.
  exact <- length(digits) == 1L && is.na(digits)
  if (exact) payload <- mark_numbers(payload)
  out <- jsonlite::toJSON(payload,
                          auto_unbox = TRUE, pretty = pretty, digits = digits,
                          null = "null", na = "null", POSIXt = "ISO8601",
                          Date = "ISO8601")
  if (exact) out[] <- gsub("\"\\\\u0002([^\"]*)\"", "\\1", out)
  out
}

# Internal: every double of the payload as the shortest of its 15, 16 and
# 17-digit forms that reads back the same number, behind a control
# character no text starts with.
#' @noRd
mark_numbers <- function(v) {
  if (is.list(v)) {
    v[] <- lapply(v, mark_numbers)
    return(v)
  }
  if (!is.double(v) || inherits(v, c("Date", "POSIXt"))) return(v)
  num <- as.numeric(v)
  txt <- rep(NA_character_, length(num))
  todo <- which(is.finite(num))
  for (d in 15:17) {
    if (!length(todo)) break
    s <- sprintf(paste0("%.", d, "g"), num[todo])
    fits <- as.numeric(s) == num[todo] | d == 17L
    txt[todo[fits]] <- paste0("\u0002", s[fits])
    todo <- todo[!fits]
  }
  dim(txt) <- dim(v)
  if (inherits(v, "AsIs")) I(txt) else txt
}

#' @rdname as_json
#' @export
as_json.default <- function(x, ...) {
  cpt_abort("`as_json()` writes a ggcpt result; `x` is a ", class(x)[1], ".",
            class = "bad_argument")
}

# Internal: the schema as a list, before serialisation.
#' @noRd
json_payload <- function(x, data = TRUE, assumptions = TRUE) {
  v <- x$versions %||% list()
  table_rows <- function(tb) {
    if (is.null(tb) || !NROW(tb)) return(NULL)
    tb <- as.data.frame(tb, stringsAsFactors = FALSE)
    for (nm in names(tb)) {
      if (is.list(tb[[nm]])) tb[[nm]] <- NULL else
        tb[[nm]] <- index_text(tb[[nm]])
    }
    tb
  }
  # The columns the index adds are rebuilt from it.
  table_types <- function(tb) {
    if (is.null(tb)) return(NULL)
    tb <- as.data.frame(tb, stringsAsFactors = FALSE)
    nms <- setdiff(names(tb)[!vapply(tb, is.list, logical(1))],
                   c("cp_index", "start_index", "end_index"))
    as.list(vapply(tb[nms], typeof, character(1)))
  }
  diag <- x$diagnostics %||% list()
  diag_out <- list(
    residual_dependence = diag$residual_dependence,
    na_omitted = if (!is.null(diag$na_omitted)) {
      list(positions = as.integer(diag$na_omitted$positions),
           n_observed = diag$na_omitted$n_observed)
    },
    expected_false_positives = diag$expected_false_positives)
  diag_out <- diag_out[!vapply(diag_out, is.null, logical(1))]
  constraints <- x$constraints
  if (!is.null(constraints$within)) {
    constraints$within <- as.data.frame(constraints$within)
  }
  idx <- x$index
  idx_text <- index_text(idx)
  list(
    schema = "ggchangepoint.ggcpt",
    schema_version = cpt_json_schema_version(),
    method = scalar_chr(x$method),
    engine = v$engine %||% NA_character_,
    engine_version = v$engine_version %||% NA_character_,
    ggchangepoint_version = v$ggchangepoint %||%
      as.character(utils::packageVersion("ggchangepoint")),
    r_version = v$r %||% NA_character_,
    created = v$created %||% NA_character_,
    change_in = scalar_chr(x$change_in),
    family = x$family %||% NA_character_,
    penalty = c(
      list(type = scalar_chr(x$penalty$type %||% NA_character_),
           value = suppressWarnings(as.numeric(
             x$penalty$value %||% NA_real_))[1]),
      x$penalty[intersect(c("target", "noise"), names(x$penalty))]),
    engine_args = encode_engine_args(x$engine_args),
    cp_convention = x$cp_convention %||% "left",
    n = nrow(x$data),
    index = if (!is.null(idx)) {
      list(class = class(idx)[1], label = x$index_label %||% "Index",
           tz = if (inherits(idx, "POSIXt")) attr(idx, "tzone")[1] %||% "",
           attributes = index_attributes(idx))
    },
    changepoints = table_rows(x$changepoints) %||% list(),
    segments = table_rows(x$segments) %||% list(),
    regions = table_rows(x$regions) %||% if (!is.null(x$regions)) list(),
    coefficients = table_rows(x$coefficients),
    columns = list(changepoints = table_types(x$changepoints),
                   segments = table_types(x$segments),
                   regions = table_types(x$regions),
                   coefficients = table_types(x$coefficients)),
    constraints = constraints,
    regression = if (data) encode_regression(x$regression, table_rows),
    details = encode_details(x),
    diagnostics = if (length(diag_out)) diag_out,
    assumptions = if (assumptions) {
      a <- tryCatch(cpt_assumptions(x), error = function(e) NULL)
      table_rows(a)
    },
    call = if (!is.null(x$call)) paste(deparse(x$call), collapse = " "),
    data = if (data) {
      # Every coordinate of a multivariate result: `value` alone is the
      # first, and a result read back from it was a univariate one.
      coords <- if (n_coordinates(x) > 1L) {
        w <- x$data_wide
        as.list(w[, setdiff(names(w), c("index", "index_value")),
                  drop = FALSE])
      }
      # Built in one list() so a field that does not apply stays present as
      # null, as the schema promises, rather than being left out.
      list(
        value = x$data$value,
        index = if (!is.null(idx)) idx_text else x$data$index,
        index_number = if (!is.null(idx)) index_numbers(idx, idx_text),
        fitted = x$data[["fitted"]],
        coordinates = coords)
    }
  )
}

# Internal: a time index (or a column taken from one) as text: ISO 8601 for
# dates and timestamps, with the fraction of a second where there is one,
# and the class's own format for the rest (a `yearmon` stopped with a raw
# error). Numbers and labels stay as they are.
#' @noRd
index_text <- function(v) {
  if (inherits(v, "Date") && !inherits(v, c("yearweek", "yearmonth",
                                            "yearquarter"))) {
    return(format(v, "%Y-%m-%d"))
  }
  if (inherits(v, "POSIXt")) {
    s <- as.numeric(v)
    if (all(is.na(s) | s == round(s))) {
      return(format(v, "%Y-%m-%dT%H:%M:%S%z"))
    }
    # format() cuts the fraction off rather than rounding it.
    return(format(as.POSIXct(v) + 5e-7, "%Y-%m-%dT%H:%M:%OS6%z"))
  }
  if (inherits(v, "difftime")) return(as.numeric(v))
  if (is.object(v)) return(as.character(format(v)))
  v
}

# Internal: the numbers behind an index whose text does not restore it.
#' @noRd
index_numbers <- function(idx, text) {
  if (!is.object(idx) || is.factor(idx) || inherits(idx, "POSIXlt")) {
    return(NULL)
  }
  num <- suppressWarnings(as.numeric(unclass(idx)))
  if (anyNA(num)) return(NULL)
  back <- restore_index(text, class(idx)[1], attr(idx, "tzone"))
  same <- identical(class(back), class(idx)) &&
    isTRUE(all(as.numeric(unclass(back)) == num))
  if (!same) num
}

# Internal: the classes an index is rebuilt in, and the attributes that go
# with them.
#' @noRd
index_classes <- function() {
  c("Date", "POSIXct", "yearmon", "yearqtr", "yearweek", "yearmonth",
    "yearquarter", "difftime", "hms")
}

#' @noRd
index_attributes <- function(idx) {
  if (!is.object(idx) || !class(idx)[1] %in% index_classes()) return(NULL)
  a <- attributes(idx)
  a <- a[intersect(names(a), c("class", "units", "tzone", "week_start",
                               "fiscal_start"))]
  lapply(a, as.vector)
}

# Internal: an engine argument as JSON. A single value or a plain vector is
# written as itself; one with names or dimensions, and a list, say so. NULL
# when there is no JSON form (a function, a model object).
#' @noRd
encode_value <- function(v) {
  if (is.atomic(v) && !is.object(v) && !is.complex(v) && !is.raw(v)) {
    if (is.null(names(v)) && is.null(dim(v)) && length(v)) return(v)
    return(list(type = typeof(v), value = I(as.vector(v)),
                names = names(v), dim = dim(v)))
  }
  if (is.list(v) && !is.object(v)) {
    parts <- lapply(v, encode_value)
    if (any(vapply(parts, is.null, logical(1)))) return(NULL)
    return(list(type = "list", value = unname(parts), names = names(v)))
  }
  NULL
}

#' @noRd
decode_value <- function(v) {
  if (!is.list(v)) return(v)
  if (is.null(v$type)) return(unlist(v))
  if (identical(v$type, "list")) {
    out <- lapply(v$value, decode_value)
  } else {
    out <- as.vector(unlist(v$value), v$type) %||% vector(v$type, 0L)
    if (length(v$dim)) dim(out) <- as.integer(unlist(v$dim))
  }
  if (length(v$names)) names(out) <- unlist(v$names)
  out
}

#' @noRd
encode_engine_args <- function(ea) {
  if (is.null(ea)) return(NULL)
  vals <- lapply(ea, encode_value)
  gone <- names(vals)[vapply(vals, is.null, logical(1))]
  list(values = vals[setdiff(names(vals), gone)],
       per_observation = if (length(attr(ea, "per_observation"))) {
         I(attr(ea, "per_observation"))
       },
       not_recovered = if (length(c(attr(ea, "not_recovered"), gone))) {
         I(c(attr(ea, "not_recovered"), gone))
       })
}

#' @noRd
decode_engine_args <- function(j) {
  if (is.null(j)) return(NULL)
  out <- lapply(j$values, decode_value)
  if (!length(out)) out <- list()
  if (length(j$per_observation)) {
    attr(out, "per_observation") <- unlist(j$per_observation)
  }
  if (length(j$not_recovered)) {
    attr(out, "not_recovered") <- unlist(j$not_recovered)
  }
  out
}

# Internal: the regression a fit with covariates was made on.
#' @noRd
encode_regression <- function(r, table_rows) {
  if (is.null(r)) return(NULL)
  list(formula = if (!is.null(r$formula)) {
         paste(deparse(r$formula), collapse = " ")
       },
       response = r$response,
       terms = if (!is.null(r$terms)) I(r$terms),
       seg_z = r$seg_z, family = r$family, row_order = r$row_order,
       X = if (!is.null(r$X)) as.list(as.data.frame(r$X, optional = TRUE)),
       variables = if (!is.null(r$variables)) {
         as.list(table_rows(r$variables))
       })
}

# Internal: does an expression call these functions and nothing else? Every
# call is looked at: comparing the names used with the variables let
# `y ~ system("...") + system` through.
#' @noRd
calls_only <- function(e, known) {
  if (!is.call(e)) return(TRUE)
  is.name(e[[1]]) && as.character(e[[1]]) %in% known &&
    all(vapply(as.list(e)[-1], calls_only, logical(1), known = known))
}

#' @noRd
decode_regression <- function(j) {
  if (is.null(j)) return(NULL)
  f <- if (!is.null(j$formula)) {
    tryCatch(str2lang(j$formula), error = function(e) NULL)
  }
  # Only a formula: reading a file must not leave a call in it for a later
  # step to run.
  known <- c("~", "+", "-", "*", "/", "^", ":", "(", "%in%", "|", "I", "log",
             "log2", "log10", "log1p", "exp", "expm1", "sqrt", "abs", "sin",
             "cos", "tan", "poly", "scale", "factor", "offset", "as.numeric",
             "pmin", "pmax", "c", "ns", "bs")
  safe <- is.call(f) && identical(f[[1]], as.name("~")) &&
    tryCatch(calls_only(f, known), error = function(e) FALSE)
  # A name that is not one of the variables (the knots of a spline) was in
  # the session that made the fit, and could be anything in this one.
  absent <- if (safe) {
    setdiff(all.vars(f[[length(f)]]), c(names(j$variables), "pi"))
  }
  if (!is.null(j$formula) && (!safe || length(absent))) {
    cpt_inform("The formula of this result, `", scalar_chr(j$formula), "`, ",
               if (safe) {
                 paste0("uses `", paste(absent, collapse = "`, `"),
                        "`, which the file does not hold")
               } else {
                 "calls a function that is not read back from a file"
               }, ", so `$regression$formula` is left out. The design matrix ",
               "and the coefficients are there.")
    safe <- FALSE
  }
  out <- list(formula = if (safe) stats::as.formula(f, env = globalenv()),
              response = j$response, terms = j$terms, seg_z = j$seg_z,
              family = j$family, row_order = j$row_order)
  if (length(j$X)) {
    out$X <- do.call(cbind, lapply(j$X, as.numeric))
    colnames(out$X) <- names(j$X)
  }
  if (length(j$variables)) {
    out$variables <- columns_to_frame(j$variables, NROW(j$variables[[1]]))
  }
  out[!vapply(out, is.null, logical(1))]
}

# Internal: the engine-specific slots that are plain values.
#' @noRd
detail_slots <- function() {
  c("ci_level", "region_level", "region_kind", "cp_from_regions",
    "threshold_used",
    "graph", "fitness", "ar_order", "ma_order", "from_dist", "registered",
    "runtime")
}

#' @noRd
encode_details <- function(x) {
  out <- list()
  for (nm in detail_slots()) {
    v <- x[[nm]]
    if (is.atomic(v) && !is.null(v)) out[[nm]] <- as.vector(v)
  }
  if (is.list(x$baseline)) {
    out$baseline <- lapply(x$baseline, function(v) {
      if (is.null(names(v))) v else as.list(v)
    })
  }
  if (length(out)) out
}

# Internal: give a table read from JSON the columns and types it was written
# with. jsonlite reads whole numbers as integers and an empty table as an
# empty list.
#' @noRd
retype_columns <- function(tb, types) {
  if (is.null(types)) return(tb)
  if (is.null(tb) || !NROW(tb)) tb <- as.data.frame(matrix(nrow = 0L, ncol = 0L))
  tb <- as.data.frame(tb)
  for (nm in intersect(names(types), c(names(tb), if (!nrow(tb)) names(types)))) {
    if (!types[[nm]] %in% c("integer", "double", "character", "logical")) next
    v <- if (nrow(tb)) tb[[nm]] else logical(0)
    tb[[nm]] <- as.vector(v, types[[nm]])
  }
  tb
}

#' Write a result to a file, and read it back
#'
#' \code{cpt_export()} writes a result where software in any language can
#' read it; \code{cpt_import()} rebuilds a working \code{ggcpt} from the
#' file. A saved \code{.rds} already reads in any R session without this
#' package (a \code{ggcpt} is a plain list of plain data), so these are for
#' leaving R, or for a format a person can open.
#'
#' @param fit A \code{ggcpt} object.
#' @param file Path to write (\code{cpt_export()}) or read
#'   (\code{cpt_import()}).
#' @param format \code{"json"} (the full result, see \code{\link{as_json}()})
#'   or \code{"csv"} (one row per observation: \code{index}, \code{value}
#'   (for a multivariate result, one \code{value_<name>} per coordinate),
#'   the time index as \code{index_value} when there is one,
#'   \code{seg_id}, \code{fitted} and \code{is_changepoint}, which is
#'   everything needed to rebuild the segmentation but not its metadata).
#'   Defaults to the file's extension.
#' @param ... For \code{cpt_export()}, further arguments for
#'   \code{\link{as_json}()}.
#' @return \code{cpt_export()} returns \code{file}, invisibly.
#'   \code{cpt_import()} returns a \code{ggcpt} object. From JSON it has
#'   everything the exported one had except the engine's own objects
#'   (\code{$fit}, and \code{$pieces} of a fit with \code{fixed}
#'   changepoints), which are not stored, and a formula that calls a
#'   function of your own or names an object outside the data, which is not
#'   read back; its design matrix is.
#' @export
#' @family result class
#' @examplesIf requireNamespace("jsonlite", quietly = TRUE)
#' set.seed(1)
#' fit <- cpt_detect(c(rnorm(50), rnorm(50, 3)), method = "pelt")
#' path <- tempfile(fileext = ".json")
#' cpt_export(fit, path)
#' back <- cpt_import(path)
#' back$changepoints
#' unlink(path)
cpt_export <- function(fit, file, format = NULL, ...) {
  if (!is_ggcpt(fit)) {
    cpt_abort("`fit` must be a ggcpt object.", class = "bad_argument")
  }
  # validate_report_path() lets NULL through for cpt_report(), which then
  # returns the lines; an export has nowhere else to go, and NULL reached
  # the extension check as "argument is of length zero".
  if (is.null(file)) {
    cpt_abort("`file` must be the path to write to.", class = "bad_argument")
  }
  validate_report_path(file)
  format <- export_format(file, format)
  if (format == "json") {
    writeLines(as_json(fit, ...), file)
  } else {
    d <- augment.ggcpt(fit)
    if (n_coordinates(fit) > 1L) {
      # A multivariate result has no single `value`: each coordinate is
      # written as `value_<name>`, which cpt_import() reads back as the
      # matrix. Without them the file held no data at all and could not be
      # read back.
      w <- fit$data_wide
      out <- data.frame(index = d$index)
      if ("index_value" %in% names(d)) out$index_value <- d$index_value
      for (cl in setdiff(names(w), c("index", "index_value"))) {
        out[[paste0("value_", cl)]] <- w[[cl]]
      }
      out$seg_id <- d$seg_id
      out$is_changepoint <- d$is_changepoint
    } else {
      keep <- intersect(c("index", "index_value", "value", "seg_id",
                          ".fitted", "is_changepoint"), names(d))
      out <- as.data.frame(d[, keep, drop = FALSE])
      names(out)[names(out) == ".fitted"] <- "fitted"
    }
    # As in the JSON: a timestamp in local time without its offset cannot be
    # read back as a time.
    if ("index_value" %in% names(out)) {
      out$index_value <- index_text(out$index_value)
    }
    utils::write.csv(out, file, row.names = FALSE)
  }
  invisible(file)
}

#' @rdname cpt_export
#' @param method,change_in For a CSV, which carries no metadata, the method
#'   and change type to record on the rebuilt result. Defaults to
#'   \code{"imported"} and \code{"mean"}.
#' @export
cpt_import <- function(file, format = NULL, method = "imported",
                       change_in = "mean") {
  if (!is.character(file) || length(file) != 1L || !file.exists(file)) {
    cpt_abort("`file` must be the path of an existing file.",
              class = "bad_argument")
  }
  format <- export_format(file, format)
  if (format == "csv") {
    d <- utils::read.csv(file, stringsAsFactors = FALSE,
                         check.names = FALSE)
    coords <- grep("^value_", names(d), value = TRUE)
    if (!"is_changepoint" %in% names(d) ||
        (!"value" %in% names(d) && !length(coords))) {
      cpt_abort("A CSV from cpt_export() has `value` (or one `value_<name>` ",
                "per coordinate) and `is_changepoint` columns; this one has ",
                paste(names(d), collapse = ", "), ".",
                class = "bad_argument")
    }
    series <- if ("value" %in% names(d)) d$value else {
      m <- as.matrix(d[, coords, drop = FALSE])
      colnames(m) <- sub("^value_", "", coords)
      m
    }
    first <- if (is.matrix(series)) series[, 1] else series
    cp <- which(as.logical(d$is_changepoint))
    idx <- if ("index_value" %in% names(d)) restore_index(d$index_value) else
      NULL
    res <- read_back(as_ggcpt(cp, series, method = method,
                              change_in = change_in, index = idx))
    # A CSV records no call, and the one as_ggcpt() just stored is this
    # function's own code.
    res$call <- NULL
    return(restore_imported_gaps(res, first, which(is.na(first))))
  }
  need_pkg("jsonlite")
  j <- jsonlite::fromJSON(file, simplifyVector = TRUE)
  if (!identical(j$schema, "ggchangepoint.ggcpt")) {
    cpt_abort("This JSON was not written by as_json() (no ",
              "`\"schema\": \"ggchangepoint.ggcpt\"` field).",
              class = "bad_argument")
  }
  major <- as.integer(strsplit(j$schema_version %||% "1.0.0", ".",
                               fixed = TRUE)[[1]][1])
  if (!identical(major, 1L)) {
    cpt_abort("Schema version ", j$schema_version, " is newer than this ",
              "release reads (1.x). Update ggchangepoint.",
              class = "unsupported")
  }
  if (is.null(j$data)) {
    cpt_abort("The JSON has no `data` (it was written with `data = ",
              "FALSE`), so there is no series to rebuild the result on.",
              class = "capability_absent")
  }
  value <- as.numeric(j$data$value)
  series <- value
  if (length(j$data$coordinates)) {
    series <- do.call(cbind, lapply(j$data$coordinates, as.numeric))
  }
  idx <- NULL
  if (!is.null(j$index)) {
    idx <- restore_index(j$data$index, j$index$class, j$index$tz,
                         j$data$index_number, j$index$attributes)
  }
  cps <- if (length(j$changepoints) && NROW(j$changepoints)) {
    as.data.frame(j$changepoints)
  } else {
    data.frame(cp = integer(0))
  }
  cps <- retype_columns(cps, j$columns$changepoints)
  extra <- setdiff(names(cps), c("cp", "cp_value", "cp_index"))
  # A result with gaps (`na_action = "omit"`) wrote them as nulls; reading
  # it back used to stop at "`x` must be finite".
  res <- read_back(as_ggcpt(
    as.integer(cps$cp), series, method = j$method, change_in = "mean",
    penalty = list(type = j$penalty$type %||% NA_character_,
                   value = j$penalty$value %||% NA_real_),
    index = idx,
    fitted = if (!is.null(j$data$fitted)) as.numeric(j$data$fitted)))
  # A label the engine gave (`kcp`'s "running mean") is not one of the values
  # as_ggcpt() takes from a person, and stopped the import.
  res$change_in <- j$change_in
  calibrated <- intersect(c("target", "noise"), names(j$penalty))
  res$penalty[calibrated] <- j$penalty[calibrated]
  # The functional engines report the mean over the coordinates as the
  # series; as_ggcpt() took the first coordinate.
  if (!isTRUE(all.equal(res$data$value, value, tolerance = 0))) {
    res$data$value <- value
    res$changepoints$cp_value <- value[res$changepoints$cp]
    res$segments <- build_segments(value, res$changepoints$cp)
  }
  for (col in extra) res$changepoints[[col]] <- cps[[col]]
  # The states of a cpt_from_states() result are columns of its segments.
  seg <- retype_columns(j$segments, j$columns$segments)
  if (is.data.frame(seg) && nrow(seg) == nrow(res$segments)) {
    for (col in setdiff(names(seg), names(res$segments))) {
      res$segments[[col]] <- seg[[col]]
    }
  }
  gaps <- j$diagnostics$na_omitted$positions
  if (!is.null(gaps) || anyNA(value)) {
    res <- restore_imported_gaps(res, value, as.integer(gaps %||%
                                                          which(is.na(value))))
  }
  # The constraints, so a tool that re-runs the imported result replays
  # them (see rerun_constraints()).
  cons <- j$constraints
  if (length(cons)) {
    if (!is.null(cons$within)) {
      w <- as.matrix(as.data.frame(cons$within))
      storage.mode(w) <- "integer"
      dimnames(w) <- list(NULL, c("lo", "hi"))
      cons$within <- w
    }
    # An empty array reads as an empty list.
    none <- vapply(cons, function(v) is.list(v) && !length(v), logical(1))
    cons[none] <- list(integer(0))
    res$constraints <- cons
  }
  if (!is.null(j$family)) res$family <- j$family
  if (!is.null(j$coefficients) && NROW(j$coefficients)) {
    res$coefficients <- tibble::as_tibble(retype_columns(
      j$coefficients, j$columns$coefficients))
  }
  # The rest of what the file holds. The regions, their level, the residual
  # dependence and the engine arguments were written and never read, so an
  # imported `nsp` fit had lost its answer.
  if (!is.null(j$regions)) {
    rg <- retype_columns(j$regions, j$columns$regions %||%
                           list(start = "integer", end = "integer"))
    rg[c("start_index", "end_index")] <- NULL
    res$regions <- tibble::as_tibble(rg)
    if (!is.null(idx) && nrow(rg)) {
      res$regions$start_index <- idx[rg$start]
      res$regions$end_index <- idx[rg$end]
    }
  }
  for (nm in intersect(names(j$details), detail_slots())) {
    res[[nm]] <- j$details[[nm]]
  }
  if (!is.null(j$details$baseline)) {
    res$baseline <- lapply(j$details$baseline, unlist)
  }
  for (nm in setdiff(names(j$diagnostics), "na_omitted")) {
    res$diagnostics[[nm]] <- j$diagnostics[[nm]]
  }
  if (!is.null(j$engine_args)) {
    res$engine_args <- decode_engine_args(
      jsonlite::fromJSON(file, simplifyVector = FALSE)$engine_args)
  }
  res$regression <- decode_regression(j$regression)
  if (!is.null(idx)) res$index_label <- j$index$label %||% res$index_label
  res$versions <- list(engine = j$engine, engine_version = j$engine_version,
                       ggchangepoint = j$ggchangepoint_version,
                       r = j$r_version, created = j$created)
  # The call the file recorded, not the as_ggcpt() call above: reports
  # printed this function's internals as the result's "Call", and
  # cpt_verify() re-ran without the engine arguments that call carried (a
  # `Q = 1` binseg fit read back as "CHANGED").
  res$call <- import_call(j$call)
  res
}

# Internal: a result rebuilt from a file. Its gaps are its own, and what an
# uneven index means for a detector was said when it was fitted.
#' @noRd
read_back <- function(expr) {
  withCallingHandlers(with_na_allowed(expr),
                      ggchangepoint_irregular_index = function(w) {
                        invokeRestart("muffleWarning")
                      })
}

# Internal: a recorded call read back from its text, or NULL when there is
# none or it no longer parses.
#' @noRd
import_call <- function(txt) {
  if (!is.character(txt) || length(txt) != 1L || is.na(txt) ||
      !nzchar(txt)) {
    return(NULL)
  }
  cl <- tryCatch(str2lang(txt), error = function(e) NULL)
  if (is.call(cl)) cl else NULL
}

# Internal: an imported result's gaps, recorded the way cpt_detect(na_action
# = "omit") records them, so it prints, re-runs and exports like the
# original.
#' @noRd
restore_imported_gaps <- function(res, value, gaps) {
  if (!length(gaps)) return(res)
  # A row left out for a gap in a covariate, or in another coordinate, has a
  # value of its own.
  observed <- setdiff(seq_along(value), gaps)
  res$diagnostics <- res$diagnostics %||% list()
  res$diagnostics$na_omitted <- list(positions = gaps,
                                     n_observed = length(observed),
                                     observed_positions = observed)
  res$na_map <- observed
  res
}

# Internal: the format from `format` or the file's extension.
#' @noRd
export_format <- function(file, format) {
  if (is.null(format)) {
    ext <- tolower(tools::file_ext(file))
    format <- if (ext %in% c("json", "csv")) ext else {
      cpt_abort("Cannot tell the format from the extension of `", file,
                "`; pass `format = \"json\"` or `\"csv\"`.",
                class = "bad_argument")
    }
  }
  cpt_match_arg(format, c("json", "csv"), name = "format")
}

# Internal: turn an index written as text back into its class.
#' @noRd
restore_index <- function(v, cls = NULL, tz = NULL, number = NULL,
                          attrs = NULL) {
  if (is.null(v)) return(NULL)
  if (!is.null(number) && length(attrs$class) &&
      attrs$class[1] %in% index_classes()) {
    out <- as.numeric(number)
    attributes(out) <- attrs
    return(out)
  }
  if (identical(cls, "Date") || (is.null(cls) && is.character(v) &&
                                 all(grepl("^\\d{4}-\\d{2}-\\d{2}$", v)))) {
    return(as.Date(v))
  }
  if (identical(cls, "POSIXct") || (is.null(cls) && is.character(v) &&
                                    all(grepl("^\\d{4}-\\d{2}-\\d{2}T", v)))) {
    out <- as.POSIXct(v, format = "%Y-%m-%dT%H:%M:%OS%z", tz = "UTC")
    # The offset gives the instant; the zone is how it was displayed, and
    # a round trip used to hand back every timestamp in UTC.
    if (is.character(tz) && length(tz) == 1L && !is.na(tz)) {
      attr(out, "tzone") <- tz
    }
    return(out)
  }
  v
}
