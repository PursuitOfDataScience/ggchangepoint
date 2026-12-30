#' Install the engines behind a family of methods
#'
#' The package wraps a lot of upstream engines, all of them in
#' \code{Suggests} so that installing \pkg{ggchangepoint} does not drag in
#' dozens of packages nobody asked for. The cost of that choice is a
#' discovery problem: \code{cpt_detect(x, method = "smuce")} tells you to
#' install \pkg{stepR}, but only one package at a time. This installs a whole
#' family in one call.
#'
#' Every package comes from the repositories in \code{getOption("repos")}
#' except the two engines CRAN has archived, \pkg{fpop} (September 2026, at
#' its maintainer's request) and \pkg{ocp} (October 2026). Both are
#' installed from the package website
#' (\url{https://pursuitofdatascience.github.io/ggchangepoint/repo/}), a
#' CRAN-like repository that serves the last CRAN release of every engine
#' CRAN no longer does.
#'
#' @param bundle Which family to install:
#'   \describe{
#'     \item{\code{"core"}}{the engines the common methods need: \pkg{fpop},
#'       \pkg{wbs}, \pkg{breakfast}, \pkg{not}, \pkg{mosum}, \pkg{IDetect},
#'       \pkg{stepR}, \pkg{gfpop}.}
#'     \item{\code{"bayesian"}}{\pkg{bcp}, \pkg{ocp}, \pkg{Rbeast},
#'       \pkg{mcp} (which needs the JAGS library).}
#'     \item{\code{"nonparametric"}}{\pkg{cpm}, \pkg{kcpRS},
#'       \pkg{CptNonPar}, \pkg{SNSeg}.}
#'     \item{\code{"highdim"}}{\pkg{InspectChangepoint}, \pkg{ocd},
#'       \pkg{changepoint.geo}, \pkg{HDCD}, \pkg{changepoints},
#'       \pkg{hdbinseg} (which needs R 4.5 or later, and is skipped on an
#'       older one).}
#'     \item{\code{"functional"}}{\pkg{fChange}, \pkg{KWCChangepoint},
#'       \pkg{fabisearch}.}
#'     \item{\code{"regression"}}{\pkg{strucchange}, \pkg{segmented},
#'       \pkg{EnvCpt}, \pkg{DeCAFS}, \pkg{cpop}, \pkg{fastcpd},
#'       \pkg{changepointGA}.}
#'     \item{\code{"inference"}}{\pkg{nsp}, \pkg{crossvalidationCP},
#'       \pkg{changepoint.influence}, \pkg{penaltyLearning}.}
#'     \item{\code{"applied"}}{\pkg{trend}, \pkg{ChangePointTaylor},
#'       \pkg{bfast}, \pkg{wbsts}, \pkg{binsegRcpp}, \pkg{anomaly}.}
#'     \item{\code{"time"}}{index and coercion support: \pkg{zoo},
#'       \pkg{xts}, \pkg{tsibble}.}
#'     \item{\code{"reporting"}}{\pkg{gt}, \pkg{ggrepel}, \pkg{plotly},
#'       \pkg{ggiraph}, \pkg{progressr}, \pkg{jsonlite}.}
#'     \item{\code{"all"}}{every engine and extra the package knows about.}
#'   }
#'   Several bundles may be given at once.
#' @param dry_run Report what would be installed without installing
#'   anything. Defaults to \code{FALSE}.
#' @param ... Passed to \code{\link[utils]{install.packages}()}.
#'
#' @return Invisibly, a tibble with one row per package (\code{package},
#'   \code{bundle}, \code{installed_before}, \code{installed_after}).
#' @seealso \code{\link{cpt_methods}()} for the per-method installation
#'   status.
#' @export
#' @examples
#' cpt_install_engines("bayesian", dry_run = TRUE)
cpt_install_engines <- function(bundle = "core", dry_run = FALSE, ...) {
  validate_flag(dry_run, "dry_run")
  bundles <- engine_bundles()
  bundle <- cpt_match_arg(bundle, c(names(bundles), "all"), several.ok = TRUE)
  if ("all" %in% bundle) bundle <- names(bundles)

  want <- do.call(rbind, lapply(bundle, function(b) {
    tibble::tibble(package = bundles[[b]], bundle = b)
  }))
  want <- want[!duplicated(want$package), , drop = FALSE]
  want$installed_before <- vapply(want$package, engine_installed,
                                  logical(1))

  todo <- want$package[!want$installed_before]
  too_old <- todo[vapply(todo, function(p) {
    !is.null(engine_needs_r(p)) && getRversion() < engine_needs_r(p)
  }, logical(1))]
  if (length(too_old)) {
    cpt_inform("Skipping ", paste(vapply(too_old, function(p) {
      paste0(p, " (needs R ", engine_needs_r(p), ")")
    }, character(1)), collapse = ", "), ": this is R ",
    as.character(getRversion()), ".")
    todo <- setdiff(todo, too_old)
  }
  if (length(todo) == 0) {
    cpt_inform("Every ", if (length(too_old)) "other ", "package in ",
               paste(bundle, collapse = ", "), " is already installed.")
    want$installed_after <- want$installed_before
    return(invisible(want))
  }
  if (isTRUE(dry_run)) {
    cpt_inform("Would install: ", paste(todo, collapse = ", "))
    want$installed_after <- want$installed_before
    return(invisible(want))
  }
  # A package CRAN no longer serves comes from the repository that does, with
  # the caller's repositories kept behind it for its dependencies.
  elsewhere <- intersect(todo, names(engine_repos()))
  on_cran <- setdiff(todo, elsewhere)
  if (length(on_cran) > 0) {
    install_packages(on_cran, ...)
  }
  for (pkg in elsewhere) {
    args <- list(...)
    args$repos <- c(engine_repos()[[pkg]], args$repos %||% getOption("repos"))
    do.call(install_packages, c(list(pkg), args))
  }
  want$installed_after <- vapply(want$package, engine_installed,
                                 logical(1))
  failed <- setdiff(want$package[!want$installed_after], too_old)
  if (length(failed) > 0) {
    cpt_warn("These packages are still not installed: ",
             paste(failed, collapse = ", "), ". Some need system libraries ",
              "(JAGS for mcp, for example).", class = "engine_failed")
  }
  invisible(want)
}

# Internal: utils::install.packages() under a name of this package's own, so a
# test can replace it without unlocking a binding in a base-priority namespace.
#' @noRd
install_packages <- function(...) {
  utils::install.packages(...)
}

# Internal: the bundle definitions. Derived from the registry where it can
# be -- the engine column is the source of truth for which package a method
# needs -- and hand-grouped only for the non-engine extras.
#' @noRd
engine_bundles <- function() {
  reg <- builtin_registry()
  eng <- function(methods) {
    unique(reg$engine[reg$method %in% methods])
  }
  list(
    core = eng(c("fpop", "wbs", "wbs2", "not", "mosum", "idetect", "tguh",
                 "smuce", "hsmuce", "gfpop")),
    bayesian = eng(c("bcp", "bocpd", "beast", "mcp")),
    nonparametric = eng(c("cpm", "kcp", "npmojo", "sn")),
    highdim = eng(c("inspect", "ocd", "geomcp", "esac", "pilliat", "hdcov",
                    "network", "var", "sbs")),
    functional = eng(c("fmean", "fcov", "kwc", "fabisearch")),
    regression = eng(c("strucchange", "segmented", "envcpt", "decafs",
                       "cpop", "fastcpd", "ga")),
    inference = c("nsp", "crossvalidationCP", "changepoint.influence",
                  "penaltyLearning"),
    applied = eng(c("pettitt", "buishand", "snht", "taylor", "bfast",
                    "wbsts", "binsegrcpp", "capa")),
    # Only packages this one actually reads or writes through. `tsbox` and
    # `patchwork` were listed here and appear nowhere else in the package --
    # not in Suggests, not in R/, not in the tests or vignettes -- so the
    # installer was offering to fetch two dependencies that nothing could
    # then use, and the `reporting` bundle installed seven packages where
    # `@param bundle` documented six.
    time = c("zoo", "xts", "tsibble"),
    reporting = c("gt", "ggrepel", "plotly", "ggiraph", "progressr",
                  "jsonlite")
  )
}
