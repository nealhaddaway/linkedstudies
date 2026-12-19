#' Normalise a DOI
#' @param x Character vector of DOI strings or DOI URLs.
#' @return Lower-case DOIs, or NA for invalid entries.
#' @export
normalise_doi <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("^https?://(dx\\.)?doi\\.org/", "", x)
  x <- sub("^doi:\\s*", "", x, perl = TRUE)
  x[is.na(x) | !grepl("^10\\.[0-9]{4,9}/[^[:space:]]+$", x)] <- NA_character_
  x
}

scalar <- function(x, default = "") {
  if (is.null(x) || !length(x)) return(default)
  x <- unlist(x, recursive = TRUE, use.names = FALSE)
  if (!length(x) || is.na(x[1L])) return(default)
  as.character(x[1L])
}

tokens <- function(x) {
  x <- tolower(enc2utf8(scalar(x)))
  x <- gsub("<[^>]+>", " ", x)
  x <- gsub("[^[:alnum:]]+", " ", x)
  z <- strsplit(trimws(x), "[[:space:]]+")[[1L]]
  z[nzchar(z)]
}

cosine <- function(a, b) {
  if (!length(a) || !length(b)) return(NA_real_)
  vocab <- union(a, b)
  x <- tabulate(match(a, vocab), length(vocab))
  y <- tabulate(match(b, vocab), length(vocab))
  sum(x * y) / sqrt(sum(x^2) * sum(y^2))
}

author_set <- function(x) {
  a <- trimws(tolower(strsplit(scalar(x), ";", fixed = TRUE)[[1L]]))
  unique(a[nzchar(a)])
}

#' Score candidate links
#' @param seed One-row data frame with title, abstract and authors columns.
#' @param candidates Data frame with title, abstract, authors and optionally
#' relation and citation columns. Relation is a source-asserted relationship.
#' @return Candidates with separate similarity signals, score and priority.
#' @export
score_links <- function(seed, candidates) {
  stopifnot(is.data.frame(seed), nrow(seed) == 1L, is.data.frame(candidates))
  for (n in c("title", "abstract", "authors"))
    if (!n %in% names(seed) || !n %in% names(candidates))
      stop("Missing required column: ", n)
  n <- nrow(candidates)
  candidates$title_similarity <- rep(NA_real_, n)
  candidates$abstract_similarity <- rep(NA_real_, n)
  candidates$author_jaccard <- rep(NA_real_, n)
  candidates$score <- numeric(n)
  candidates$priority <- rep("low", n)
  st <- tokens(seed$title); sa <- tokens(seed$abstract); su <- author_set(seed$authors)
  for (i in seq_len(n)) {
    ct <- tokens(candidates$title[i]); ca <- tokens(candidates$abstract[i])
    cu <- author_set(candidates$authors[i])
    ts <- cosine(st, ct); ab <- cosine(sa, ca)
    au <- if (length(su) && length(cu)) length(intersect(su, cu))/length(union(su, cu)) else NA_real_
    candidates$title_similarity[i] <- ts
    candidates$abstract_similarity[i] <- ab
    candidates$author_jaccard[i] <- au
    sig <- c(ts, ab, au); weights <- c(.45, .35, .20)
    valid <- !is.na(sig)
    s <- if (any(valid)) sum(sig[valid] * weights[valid])/sum(weights[valid]) else 0
    rel <- if ("relation" %in% names(candidates)) scalar(candidates$relation[i]) else ""
    candidates$score[i] <- round(s, 4)
    candidates$priority[i] <- if (nzchar(rel)) "explicit link" else if (s >= .75 && sum(valid) >= 2L) "high" else if (s >= .45) "review" else "low"
  }
  candidates[order(candidates$priority != "explicit link", -candidates$score), , drop = FALSE]
}

empty_records <- function() {
  data.frame(doi = character(), title = character(), abstract = character(),
    authors = character(), year = character(), type = character(), url = character(),
    source = character(), relation = character(), citation = character(),
    stringsAsFactors = FALSE)
}

record <- function(doi = "", title = "", abstract = "", authors = "", year = "",
                   type = "", url = "", source = "", relation = "", citation = "") {
  doi <- normalise_doi(scalar(doi))
  data.frame(doi = doi, title = scalar(title), abstract = scalar(abstract),
    authors = scalar(authors), year = scalar(year), type = scalar(type),
    url = scalar(url), source = scalar(source), relation = scalar(relation),
    citation = scalar(citation), stringsAsFactors = FALSE)
}

merge_records <- function(x, seed_doi) {
  if (!nrow(x)) return(x)
  x <- x[is.na(x$doi) | x$doi != seed_doi, , drop = FALSE]
  key <- ifelse(!is.na(x$doi), paste0("doi:", x$doi),
    ifelse(nzchar(x$url), paste0("url:", x$url), paste0("title:", tolower(trimws(x$title)))))
  groups <- split(seq_len(nrow(x)), factor(key, levels = unique(key)))
  out <- lapply(groups, function(idx) {
    z <- x[idx, , drop = FALSE]; row <- z[1L, , drop = FALSE]
    for (nm in c("title", "abstract", "authors", "year", "type", "url")) {
      vals <- z[[nm]]; good <- which(!is.na(vals) & nzchar(vals))
      if (length(good)) row[[nm]] <- vals[good[1L]]
    }
    for (nm in c("source", "relation", "citation"))
      row[[nm]] <- paste(unique(z[[nm]][!is.na(z[[nm]]) & nzchar(z[[nm]])]), collapse = "; ")
    row
  })
  if (!length(out)) return(empty_records())
  do.call(rbind, out)
}

# Read one DOI per RIS record, retaining missing values for reporting.
ris_dois <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- sub("^\ufeff", "", lines)
  out <- character()
  fields <- character()
  in_record <- FALSE
  flush <- function() {
    candidates <- normalise_doi(fields)
    good <- candidates[!is.na(candidates)]
    if (length(good)) good[1L] else NA_character_
  }
  for (line in lines) {
    m <- regexec("^([A-Za-z0-9]{2})[[:space:]]*-[[:space:]]?(.*)$", line, perl = TRUE)
    parts <- regmatches(line, m)[[1L]]
    if (!length(parts)) next
    tag <- toupper(parts[2L]); value <- trimws(parts[3L])
    if (tag == "TY") {
      if (in_record) out <- c(out, flush())
      fields <- character(); in_record <- TRUE
    } else if (tag == "ER") {
      if (in_record) out <- c(out, flush())
      fields <- character(); in_record <- FALSE
    } else if (tag %in% c("DO", "UR", "ID")) {
      in_record <- TRUE
      if (tag == "DO") fields <- c(value, fields) else fields <- c(fields, value)
    } else {
      in_record <- TRUE
    }
  }
  if (in_record) out <- c(out, flush())
  out
}


# Keep reviewed links separate from duplicate and other screening decisions.
accepted_links <- function(x) {
  if (!"decision" %in% names(x)) return(x[0, , drop = FALSE])
  x[x$decision %in% c("Same study", "Version", "Correction or retraction"), , drop = FALSE]
}
