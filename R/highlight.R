# Word positions refer to the original text so punctuation and case are preserved.
word_spans <- function(x) {
  x <- enc2utf8(scalar(x))
  m <- gregexpr("[\\p{L}\\p{N}]+", x, perl = TRUE)[[1L]]
  if (m[1L] < 0L) return(list(text = x, words = character(), start = integer(), end = integer()))
  ends <- m + attr(m, "match.length") - 1L
  words <- tolower(substring(x, m, ends))
  list(text = x, words = words, start = as.integer(m), end = as.integer(ends))
}

ngram_keys <- function(words, n) {
  if (length(words) < n) return(character())
  vapply(seq_len(length(words) - n + 1L), function(i)
    paste(words[i:(i + n - 1L)], collapse = "\u001f"), "")
}

escape_text <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

mark_spans <- function(spans, marked) {
  x <- spans$text
  if (!length(marked) || !any(marked)) return(escape_text(x))
  runs <- rle(marked)
  last <- cumsum(runs$lengths)
  first <- last - runs$lengths + 1L
  out <- character(); pos <- 1L
  for (k in which(runs$values)) {
    a <- spans$start[first[k]]; b <- spans$end[last[k]]
    if (pos < a) out <- c(out, escape_text(substr(x, pos, a - 1L)))
    out <- c(out, paste0('<mark class="overlap">', escape_text(substr(x, a, b)), '</mark>'))
    pos <- b + 1L
  }
  if (pos <= nchar(x)) out <- c(out, escape_text(substr(x, pos, nchar(x))))
  paste0(out, collapse = "")
}

highlight_passages <- function(a, b, n) {
  x <- word_spans(a); y <- word_spans(b)
  kx <- ngram_keys(x$words, n); ky <- ngram_keys(y$words, n)
  shared <- intersect(kx, ky)
  mark <- function(spans, keys) {
    hit <- rep(FALSE, length(spans$words))
    for (i in which(keys %in% shared)) hit[i:(i + n - 1L)] <- TRUE
    mark_spans(spans, hit)
  }
  c(seed = mark(x, kx), candidate = mark(y, ky))
}

# Require at least one shared complete name word. Initials alone do not qualify.
author_words <- function(x) {
  w <- word_spans(x)$words
  unique(w[grepl("^\\p{L}{2,}$", w, perl = TRUE) & !w %in% c("and", "et", "al")])
}

has_author_overlap <- function(a, b) {
  length(intersect(author_words(a), author_words(b))) > 0L
}

highlight_authors <- function(a, b) {
  x <- word_spans(a); y <- word_spans(b)
  shared <- intersect(author_words(a), author_words(b))
  c(seed = mark_spans(x, x$words %in% shared),
    candidate = mark_spans(y, y$words %in% shared))
}
