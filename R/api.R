safe_message <- function(e, secrets = character()) {
  msg <- conditionMessage(e)
  for (secret in secrets[nzchar(secrets)]) {
    msg <- gsub(secret, "[redacted]", msg, fixed = TRUE)
    msg <- gsub(utils::URLencode(secret, reserved = TRUE), "[redacted]", msg, fixed = TRUE)
  }
  gsub("https?://[^[:space:]]+", "[URL omitted]", msg, perl = TRUE)
}

get_json <- function(url, query = list(), timeout = 12) {
  req <- httr2::request(url)
  if (length(query)) req <- do.call(httr2::req_url_query, c(list(req), query))
  req <- httr2::req_user_agent(req, "linkedstudies/0.1.0 (R study linkage prototype)")
  req <- httr2::req_timeout(req, timeout)
  req <- httr2::req_retry(req, max_tries = 2, max_seconds = 15)
  httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
}

unindex <- function(idx) {
  if (is.null(idx) || !length(idx)) return("")
  words <- rep(names(idx), lengths(idx))
  pos <- suppressWarnings(as.integer(unlist(idx, use.names = FALSE)))
  if (!length(pos) || anyNA(pos) || any(pos < 0) || max(pos) > 1000000) return("")
  out <- rep("", max(pos) + 1L)
  out[pos + 1L] <- words
  paste(out[nzchar(out)], collapse = " ")
}

oa_record <- function(w, relation = "", citation = "") {
  authors <- vapply(w$authorships %||% list(), function(a) scalar(a$author$display_name), "")
  record(w$doi, w$display_name %||% w$title, unindex(w$abstract_inverted_index),
    paste(authors[nzchar(authors)], collapse = "; "), w$publication_year, w$type,
    w$id, "OpenAlex", relation, citation)
}

`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a

cross_record <- function(w, relation = "") {
  authors <- vapply(w$author %||% list(), function(a) {
    trimws(paste(scalar(a$given), scalar(a$family), scalar(a$name)))
  }, "")
  year <- tryCatch(w$issued[["date-parts"]][[1L]][[1L]], error = function(e) "")
  record(w$DOI, w$title, gsub("<[^>]+>", " ", scalar(w$abstract)),
    paste(authors[nzchar(authors)], collapse = "; "), year, w$type, w$URL, "Crossref", relation)
}

ep_record <- function(w) {
  authors <- vapply(w$authorList$author %||% list(), function(a) scalar(a$fullName), "")
  record(w$doi, w$title, gsub("<[^>]+>", " ", scalar(w$abstractText)),
    if (length(authors)) paste(authors, collapse = "; ") else scalar(w$authorString),
    w$pubYear, scalar(w$pubType), if (nzchar(scalar(w$id))) paste0("https://europepmc.org/article/", scalar(w$source), "/", scalar(w$id)) else "",
    "Europe PMC")
}

#' Discover candidate reports for a DOI
#' @param doi Seed DOI.
#' @param limit Maximum results per search or citation route (1-100).
#' @param google Enable optional SerpAPI Google search.
#' @param serpapi_key SerpAPI key, defaults to environment variable SERPAPI_KEY.
#' @param openalex_key OpenAlex key, defaults to OPENALEX_API_KEY.
#' @return List with seed, scored candidates and a log of route outcomes.
#' @export
discover_links <- function(doi, limit = 25L, google = FALSE,
                           serpapi_key = Sys.getenv("SERPAPI_KEY"),
                           openalex_key = Sys.getenv("OPENALEX_API_KEY")) {
  doi <- normalise_doi(doi)
  if (length(doi) != 1L || is.na(doi)) stop("Enter one valid DOI.")
  limit <- as.integer(limit)
  if (length(limit) != 1L || is.na(limit) || limit < 1L || limit > 100L) stop("limit must be 1-100.")
  if (google && !nzchar(serpapi_key)) stop("Google search requires a SerpAPI key.")
  logs <- list(); pieces <- list()
  run <- function(route, fn) {
    tryCatch({
      ans <- fn()
      logs[[length(logs) + 1L]] <<- data.frame(route = route, status = "ok", detail = "")
      ans
    }, error = function(e) {
      # Avoid including request URLs, which can contain API keys.
      logs[[length(logs) + 1L]] <<- data.frame(route = route, status = "unavailable",
        detail = safe_message(e, c(serpapi_key, openalex_key)))
      NULL
    })
  }
  add <- function(x) {
    if (is.data.frame(x) && nrow(x)) pieces[[length(pieces) + 1L]] <<- x
  }
  oa <- function(path = "", query = list()) {
    if (nzchar(openalex_key)) query$api_key <- openalex_key
    get_json(paste0("https://api.openalex.org/works", path), query)
  }
  oa_seed <- run("OpenAlex DOI", function() oa(paste0("/doi:", utils::URLencode(doi, reserved = FALSE))))
  cr <- run("Crossref DOI", function() get_json(paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = TRUE)))$message)
  ep <- run("Europe PMC DOI", function() {
    z <- get_json("https://www.ebi.ac.uk/europepmc/webservices/rest/search",
      list(query = paste0('DOI:"', doi, '"'), format = "json", resultType = "core", pageSize = 5))
    z$resultList$result
  })
  seeds <- list()
  if (!is.null(oa_seed)) seeds[[length(seeds)+1L]] <- oa_record(oa_seed)
  if (!is.null(cr)) seeds[[length(seeds)+1L]] <- cross_record(cr)
  if (length(ep)) seeds[[length(seeds)+1L]] <- ep_record(ep[[1L]])
  if (!length(seeds)) {
    log <- do.call(rbind, logs)
    stop(structure(list(message = "No source returned seed metadata. See the search log.",
      call = NULL, log = log), class = c("linkedstudies_lookup_error", "error", "condition")))
  }
  seed <- seeds[[1L]]
  for (z in seeds) for (nm in c("title", "abstract", "authors", "year", "type", "url"))
    if (!nzchar(seed[[nm]]) && nzchar(z[[nm]])) seed[[nm]] <- z[[nm]]
  seed$doi <- doi
  # Source-asserted Crossref relations and update notices.
  if (!is.null(cr)) {
    rels <- cr$relation %||% list()
    for (kind in names(rels)) for (rel in rels[[kind]]) {
      d <- normalise_doi(rel$id)
      if (length(d) && !is.na(d)) add(record(d, source = "Crossref", relation = kind,
        url = paste0("https://doi.org/", d)))
    }
    for (upd in cr[["update-to"]] %||% list()) {
      d <- normalise_doi(upd$DOI)
      if (length(d) && !is.na(d)) add(record(d, source = "Crossref",
        relation = paste0("update-to:", scalar(upd$type)), url = paste0("https://doi.org/", d)))
    }
  }
  reverse <- run("Crossref incoming relations", function() {
    z <- get_json("https://api.crossref.org/works", list(
      filter = paste0("relation.object:", doi), rows = limit))
    z$message$items
  })
  for (w in reverse %||% list()) add(cross_record(w, "incoming relation"))
  updates <- run("Crossref incoming updates", function() {
    get_json("https://api.crossref.org/works", list(filter = paste0("updates:", doi), rows = limit))$message$items
  })
  for (w in updates %||% list()) add(cross_record(w, "incoming update"))
  dc <- run("DataCite incoming relations", function() {
    get_json("https://api.datacite.org/dois", list(
      query = paste0('relatedIdentifiers.relatedIdentifier:"', doi, '"'),
      `page[size]` = limit))$data
  })
  for (w in dc %||% list()) {
    a <- w$attributes
    creators <- vapply(a$creators %||% list(), function(v) scalar(v$name), "")
    titles <- a$titles %||% list()
    add(record(a$doi %||% w$id, if (length(titles)) titles[[1L]]$title else "",
      authors = paste(creators, collapse = "; "), year = a$publicationYear,
      type = a$types$resourceTypeGeneral, url = a$url, source = "DataCite",
      relation = "DataCite related identifier"))
  }
  dc_seed <- run("DataCite DOI", function() {
    get_json(paste0("https://api.datacite.org/dois/", utils::URLencode(doi, reserved = TRUE)))$data$attributes
  })
  for (rel in dc_seed$relatedIdentifiers %||% list()) {
    d <- normalise_doi(rel$relatedIdentifier)
    if (length(d) && !is.na(d)) add(record(d, source = "DataCite",
      relation = paste0("DataCite:", scalar(rel$relationType)), url = paste0("https://doi.org/", d)))
  }
  if (!is.null(dc_seed) && !nzchar(seed$title) && length(dc_seed$titles))
    seed$title <- scalar(dc_seed$titles[[1L]]$title)
  if (nzchar(seed$title)) {
    found <- run("OpenAlex title search", function() oa(query = list(search = substr(seed$title, 1, 300), per_page = limit))$results)
    for (w in found %||% list()) add(oa_record(w))
    # Search within the first author's works as an additional discovery route.
    first_author <- tryCatch(scalar(oa_seed$authorships[[1L]]$author$id), error = function(e) "")
    if (nzchar(first_author)) {
      by_author <- run("OpenAlex author and title search", function() oa(query = list(
        filter = paste0("author.id:", sub(".*/", "", first_author)),
        search = substr(seed$title, 1, 300), per_page = limit))$results)
      for (w in by_author %||% list()) add(oa_record(w))
    }
    found <- run("Europe PMC title search", function() {
      q <- gsub('[^[:alnum:] ]', ' ', seed$title)
      get_json("https://www.ebi.ac.uk/europepmc/webservices/rest/search", list(
        query = paste0('TITLE:"', substr(trimws(q), 1, 200), '"'), format = "json",
        resultType = "core", pageSize = limit))$resultList$result
    })
    for (w in found %||% list()) add(ep_record(w))
  }
  if (!is.null(oa_seed) && nzchar(scalar(oa_seed$id))) {
    wid <- sub(".*/", "", scalar(oa_seed$id))
    incoming <- run("OpenAlex citing works", function() oa(query = list(filter = paste0("cites:", wid), per_page = limit))$results)
    for (w in incoming %||% list()) add(oa_record(w, citation = "cites seed"))
    refs <- sub(".*/", "", unlist(oa_seed$referenced_works %||% list(), use.names = FALSE))
    refs <- utils::head(refs, limit)
    if (length(refs)) {
      outgoing <- run("OpenAlex references", function() oa(query = list(
        filter = paste0("openalex:", paste(refs, collapse = "|")), per_page = limit))$results)
      for (w in outgoing %||% list()) add(oa_record(w, citation = "seed cites candidate"))
    }
  }
  if (google) {
    g <- run("Google via SerpAPI", function() get_json("https://serpapi.com/search.json",
      list(engine = "google", q = paste0('"', seed$title, '"'), api_key = serpapi_key))$organic_results)
    for (w in g %||% list()) {
      link <- scalar(w$link)
      d <- if (grepl("^https?://(dx\\.)?doi\\.org/", link, ignore.case = TRUE)) normalise_doi(link) else NA_character_
      add(record(d, w$title, url = link, source = "Google via SerpAPI"))
    }
  }
  candidates <- if (length(pieces)) merge_records(do.call(rbind, pieces), doi) else empty_records()
  # Resolve bare DOI relations so reviewers can inspect their metadata.
  bare <- which(!is.na(candidates$doi) & !nzchar(candidates$title))
  for (i in utils::head(bare, 5L)) {
    d <- candidates$doi[i]
    meta <- run(paste0("Linked DOI metadata: ", i), function() {
      get_json(paste0("https://api.crossref.org/works/", utils::URLencode(d, reserved = TRUE)))$message
    })
    if (!is.null(meta)) {
      z <- cross_record(meta)
      for (nm in c("title", "abstract", "authors", "year", "type"))
        if (nzchar(z[[nm]])) candidates[[nm]][i] <- z[[nm]]
    }
  }
  # Exclude candidates without a shared complete author-name word.
  keep <- vapply(candidates$authors, function(x) has_author_overlap(seed$authors, x), logical(1))
  logs[[length(logs) + 1L]] <- data.frame(route = "Author overlap filter", status = "ok",
    detail = paste(sum(keep), "retained;", sum(!keep), "removed (including missing authors)"))
  candidates <- candidates[keep, , drop = FALSE]
  candidates <- score_links(seed, candidates)
  list(seed = seed, candidates = candidates, log = do.call(rbind, logs))
}
