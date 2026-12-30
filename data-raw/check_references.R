# Every reference the package prints, against the record of its publisher.
# Four entries of the bibliographies shipped with 0.8.0 named papers that do
# not exist and two carried the DOI of another paper; all six had passed
# review by eye. This compares title, year, volume and first page of each
# entry in both .bib files, and of every DOI in the cpt_cite() table, with
# Crossref or arXiv. Run at the release gate, with a network, never on CRAN:
#   module load R/4.4.1
#   Rscript data-raw/check_references.R
# It ends with an error when an entry disagrees. Entries without a DOI cannot
# be looked up and must be on the list below, which says where each was
# checked by hand.
by_hand <- c(
  rcore = "R's own citation()",
  arlot2019kernel = "jmlr.org/papers/v20/16-155.html",
  romano2023focus = "jmlr.org/papers/v24/21-1230.html",
  londschien2023changeforest = "jmlr.org/papers/v24/22-0512.html",
  demsar2006statistical = "jmlr.org/papers/v7/demsar06a.html",
  hocking2013penalties = "proceedings.mlr.press/v28/hocking13.html",
  rinaldo2021hdreg = "proceedings.mlr.press/v130/rinaldo21a.html",
  muggeo2008segmented = "R News 8(1), cran.r-project.org/doc/Rnews",
  li2024changepointga = "journal.r-project.org/articles/RJ-2026-058",
  taylor2000changepoint = "a self-published book",
  vostrikova1981detecting = "MathSciNet, Soviet Math. Dokl. 24, 55-59")

read_bib <- function(file) {
  txt <- paste(readLines(file, encoding = "UTF-8", warn = FALSE),
               collapse = "\n")
  at <- gregexpr("@[A-Za-z]+\\{", txt)[[1]]
  entries <- lapply(seq_along(at), function(i) {
    end <- if (i < length(at)) at[i + 1] - 1 else nchar(txt)
    substr(txt, at[i], end)
  })
  field <- function(e, name) {
    m <- regexpr(paste0("(?s)\\n\\s*", name, "\\s*=\\s*\\{(.*?)\\}\\s*(,\\s*",
                        "\\n|\\n\\})"), e, perl = TRUE)
    if (m < 0) return(NA_character_)
    s <- attr(m, "capture.start")[1]
    trimws(substr(e, s, s + attr(m, "capture.length")[1] - 1))
  }
  do.call(rbind, lapply(entries, function(e) {
    e <- paste0(e, "\n")
    data.frame(file = basename(file),
               key = sub("(?s)^@[A-Za-z]+\\{([^,]+),.*$", "\\1", e,
                         perl = TRUE),
               title = field(e, "title"), year = field(e, "year"),
               volume = field(e, "volume"), pages = field(e, "pages"),
               doi = field(e, "doi"), stringsAsFactors = FALSE)
  }))
}

# A journal can be slow or say "not now" (HTTP 429), so a request is tried
# a few times with a growing pause before it counts as failed.
fetch <- function(url, parse) {
  for (wait in c(1, 5, 15, 40)) {
    out <- tryCatch(suppressWarnings(parse(url)), error = function(e) NULL)
    if (!is.null(out)) return(out)
    Sys.sleep(wait)
  }
  NULL
}

lookup <- function(doi) {
  Sys.sleep(1)
  if (grepl("^10\\.48550/arxiv\\.", tolower(doi))) {
    id <- sub("^10\\.48550/arxiv\\.", "", tolower(doi))
    txt <- fetch(paste0("https://export.arxiv.org/api/query?id_list=", id),
                 function(u) {
      con <- url(u)
      on.exit(close(con))
      paste(readLines(con, warn = FALSE), collapse = " ")
    })
    if (is.null(txt)) return(NULL)
    entry <- sub("^.*?<entry>", "", txt, perl = TRUE)
    return(list(title = sub("^.*?<title>(.*?)</title>.*$", "\\1", entry,
                            perl = TRUE),
                years = sub("^.*?<published>(\\d{4}).*$", "\\1", entry,
                            perl = TRUE),
                volume = NA_character_, page = NA_character_))
  }
  m <- fetch(paste0("https://api.crossref.org/works/",
                    utils::URLencode(doi, reserved = FALSE)),
             function(u) jsonlite::read_json(u)$message)
  if (is.null(m)) return(NULL)
  years <- unlist(lapply(c("published-print", "published-online", "issued"),
                         function(k) m[[k]][["date-parts"]][[1]][[1]]))
  first <- function(x) if (length(x)) as.character(x[[1]]) else NA_character_
  list(title = paste(c(first(m$title), first(m$subtitle)), collapse = " "),
       years = as.character(years), volume = first(m$volume),
       page = first(if (length(m$page)) m$page else m[["article-number"]]))
}

plain <- function(s) {
  s <- gsub("<[^>]+>|\\\\[a-z]+|[{}$\\\\]", " ", s)
  s <- iconv(s, "UTF-8", "ASCII//TRANSLIT", sub = "")
  trimws(gsub("[^a-z0-9]+", " ", tolower(s)))
}
same_title <- function(ours, theirs) {
  a <- plain(ours)
  b <- sub(" NA$| na$", "", plain(theirs))
  # A publisher may add or drop a subtitle.
  startsWith(b, a) || startsWith(a, b) ||
    utils::adist(a, b)[1] <= 0.12 * nchar(a)
}

compare <- function(row) {
  rec <- lookup(row$doi)
  if (is.null(rec)) return("no answer from the registry")
  bad <- character(0)
  if (!same_title(row$title, rec$title)) {
    bad <- c(bad, sprintf("title is \"%s\"", trimws(rec$title)))
  }
  if (length(rec$years) && !row$year %in% rec$years) {
    bad <- c(bad, sprintf("year is %s", paste(unique(rec$years),
                                              collapse = " or ")))
  }
  if (!is.na(row$volume) && !is.na(rec$volume) && row$volume != rec$volume) {
    bad <- c(bad, sprintf("volume is %s", rec$volume))
  }
  first_page <- function(p) sub("[-\u2013].*$", "", gsub("\\s", "", p))
  if (!is.na(row$pages) && !is.na(rec$page) &&
      first_page(row$pages) != first_page(rec$page)) {
    bad <- c(bad, sprintf("pages are %s", rec$page))
  }
  paste(bad, collapse = "; ")
}

bib <- rbind(read_bib("inst/REFERENCES.bib"),
             read_bib("vignettes/vignette_reference.bib"))
no_doi <- setdiff(bib$key[is.na(bib$doi)], names(by_hand))
if (length(no_doi)) {
  message("No DOI, and not on the list checked by hand: ",
          paste(no_doi, collapse = ", "))
}
todo <- unique(bib[!is.na(bib$doi), c("key", "title", "year", "volume",
                                      "pages", "doi")])

# cpt_cite() prints whole references; the DOI in one is checked for title
# and year.
source("R/cite.R", local = (cite_env <- new.env()))
refs <- cite_env$cpt_references()
has <- regexpr("doi:10\\.[^ ]+[^. ]", refs$reference)
cited <- data.frame(
  key = paste0("cpt_cite(\"", refs$method[has > 0], "\")"),
  title = sub("^.*?\\(\\d{4}\\)\\. (.*?)\\. .*$", "\\1",
              refs$reference[has > 0], perl = TRUE),
  year = sub("^.*?\\((\\d{4})\\).*$", "\\1", refs$reference[has > 0],
             perl = TRUE),
  volume = NA_character_, pages = NA_character_,
  doi = sub("^doi:", "", regmatches(refs$reference, has)),
  stringsAsFactors = FALSE)
todo <- rbind(todo, cited)

problems <- vapply(seq_len(nrow(todo)), function(i) compare(todo[i, ]), "")
wrong <- nzchar(problems)
for (i in which(wrong)) message(todo$key[i], " (", todo$doi[i], "): ",
                                problems[i])
message(sum(!wrong), " of ", nrow(todo), " references agree with their ",
        "registry; ", length(by_hand), " have no DOI and were checked by ",
        "hand.")
if (any(wrong) || length(no_doi)) quit("no", status = 1)
