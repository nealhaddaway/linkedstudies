\name{discover_links}
\alias{discover_links}
\title{Discover candidate reports}
\usage{
discover_links(doi, limit = 25L, google = FALSE,
  serpapi_key = Sys.getenv("SERPAPI_KEY"),
  openalex_key = Sys.getenv("OPENALEX_API_KEY"))
}
\arguments{
\item{doi}{One seed DOI.}
\item{limit}{Maximum results per search route, from 1 to 100.}
\item{google}{Whether to search Google via SerpAPI.}
\item{serpapi_key}{SerpAPI key.}
\item{openalex_key}{OpenAlex API key.}
}
\value{A list containing seed metadata, scored candidates and a route log.}
\description{Query scholarly metadata services and rank possible links for review.}
