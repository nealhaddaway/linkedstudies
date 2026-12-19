# Internal, serialisable batch state. API keys are supplied at run time only.
new_batch <- function(dois, limit = 25L, google = FALSE) {
  d <- unique(normalise_doi(dois))
  d <- d[!is.na(d)]
  if (!length(d)) stop("Enter at least one valid DOI.")
  list(format_version = 1L,
    settings = list(limit = as.integer(limit), google = isTRUE(google)),
    queue = data.frame(doi = d, status = "Pending", attempts = 0L,
      message = "", stringsAsFactors = FALSE),
    rows = NULL, seeds = NULL, logs = NULL)
}

bind_batch_rows <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.null(b)) return(a)
  rbind(a, b)
}

candidate_key <- function(x) {
  if (!nrow(x)) return(character())
  ifelse(!is.na(x$doi) & nzchar(x$doi), paste0("doi:", x$doi),
    ifelse(!is.na(x$url) & nzchar(x$url), paste0("url:", x$url),
      paste0("title:", tolower(trimws(x$title)))))
}

# Retain decisions and previously found candidates when a DOI is retried.
merge_batch_candidates <- function(old, fresh, doi) {
  old <- add_review_fields(old)
  fresh <- add_review_fields(fresh)
  if (is.null(old) || !nrow(old)) return(fresh)
  previous <- which(old$seed_doi == doi)
  if (!length(previous)) return(bind_batch_rows(old, fresh))
  old_keys <- candidate_key(old[previous, , drop = FALSE])
  match_old <- match(candidate_key(fresh), old_keys)
  found <- which(!is.na(match_old))
  if (length(found)) {
    positions <- previous[match_old[found]]
    fresh$decision[found] <- old$decision[positions]
    fresh$notes[found] <- old$notes[positions]
    fresh$same_study_type[found] <- old$same_study_type[positions]
    fresh$same_study_other[found] <- old$same_study_other[positions]
    old[positions, names(fresh)] <- fresh[found, , drop = FALSE]
  }
  bind_batch_rows(old, fresh[is.na(match_old), , drop = FALSE])
}

batch_step <- function(batch, discover = discover_links, key = "", oak = "") {
  batch <- upgrade_batch(batch)
  i <- which(batch$queue$status == "Pending")[1L]
  if (is.na(i)) return(batch)
  doi <- batch$queue$doi[i]
  batch$queue$attempts[i] <- batch$queue$attempts[i] + 1L
  result <- tryCatch(discover(doi, batch$settings$limit, batch$settings$google, key, oak),
    error = function(e) e)
  if (inherits(result, "error")) {
    batch$queue$status[i] <- "Failed"
    batch$queue$message[i] <- safe_message(result, c(key, oak))
    log <- if (inherits(result, "linkedstudies_lookup_error") && !is.null(result$log)) {
      result$log
    } else data.frame(route = "seed lookup", status = "failed", detail = batch$queue$message[i])
  } else {
    z <- result$candidates
    z$seed_doi <- rep(doi, nrow(z))
    z$seed_title <- rep(result$seed$title, nrow(z))
    z$decision <- rep("Unreviewed", nrow(z))
    z$notes <- rep("", nrow(z))
    z <- add_review_fields(z)
    batch$rows <- merge_batch_candidates(batch$rows, z, doi)
    if (!is.null(batch$seeds))
      batch$seeds <- batch$seeds[batch$seeds$doi != doi, , drop = FALSE]
    batch$seeds <- bind_batch_rows(batch$seeds, result$seed)
    log <- result$log
    partial <- any(log$status != "ok")
    batch$queue$status[i] <- if (partial) "Partial" else "Completed"
    batch$queue$message[i] <- if (partial) "One or more search routes were unavailable." else ""
  }
  log$seed_doi <- rep(doi, nrow(log))
  log$attempt <- rep(batch$queue$attempts[i], nrow(log))
  batch$logs <- bind_batch_rows(batch$logs, log)
  batch
}

queue_retry <- function(batch, doi = NULL) {
  eligible <- batch$queue$status %in% c("Failed", "Partial")
  if (!is.null(doi)) eligible <- eligible & batch$queue$doi %in% doi
  batch$queue$status[eligible] <- "Pending"
  batch$queue$message[eligible] <- "Queued for retry."
  batch
}

valid_batch <- function(x) {
  is.list(x) && identical(x$format_version, 1L) &&
    is.list(x$settings) && length(x$settings$limit) == 1L &&
    is.numeric(x$settings$limit) && !is.na(x$settings$limit) &&
    x$settings$limit >= 1 && x$settings$limit <= 100 &&
    is.logical(x$settings$google) && length(x$settings$google) == 1L &&
    !is.na(x$settings$google) && is.data.frame(x$queue) &&
    all(c("doi", "status", "attempts", "message") %in% names(x$queue)) &&
    nrow(x$queue) > 0L && !anyNA(normalise_doi(x$queue$doi)) &&
    !anyDuplicated(x$queue$doi) &&
    all(x$queue$status %in% c("Pending", "Completed", "Partial", "Failed")) &&
    (is.null(x$rows) || (is.data.frame(x$rows) && all(c("doi", "title", "abstract",
      "authors", "seed_doi", "decision", "notes") %in% names(x$rows)))) &&
    (is.null(x$seeds) || (is.data.frame(x$seeds) && "doi" %in% names(x$seeds))) &&
    (is.null(x$logs) || is.data.frame(x$logs))
}

# Older checkpoints may predate the document-type fields.
add_review_fields <- function(rows) {
  if (is.null(rows)) return(NULL)
  for (name in c("same_study_type", "same_study_other")) {
    if (!name %in% names(rows)) rows[[name]] <- rep("", nrow(rows))
    rows[[name]][is.na(rows[[name]])] <- ""
  }
  rows
}

upgrade_batch <- function(batch) {
  batch$rows <- add_review_fields(batch$rows)
  batch
}
