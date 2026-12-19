\name{score_links}
\alias{score_links}
\title{Score candidate links}
\usage{score_links(seed, candidates)}
\arguments{
\item{seed}{One-row data frame with title, abstract and authors.}
\item{candidates}{Data frame with title, abstract and authors. Optional relation
and citation columns hold source evidence.}
}
\value{Candidates ordered by explicit relationship and score, with similarity
columns and a priority label.}
\description{Calculate deterministic token cosine and author Jaccard scores.
Authors should be separated by semicolons.}
