# linkedstudies

A **prototype** R package and local Shiny app for finding and reviewing documents that may report the same study. A document may belong to several studies, and several documents may report one study. The app proposes links between documents; it does not assign definitive study IDs.

## Install and launch

In a fresh RStudio session:

```r
install.packages("remotes")
remotes::install_github("nealhaddaway/linkedstudies", upgrade = "never")
linkedstudies::linkedstudies_app()
```

Enter a DOI or paste several, or upload an RIS file or a CSV containing a `doi` column. The app reads DOI, URL and identifier fields in RIS records and reports records without a valid DOI. Duplicate DOIs are searched once. Searches run sequentially and may take time. Each API request has a 12-second timeout, with limited retries. Review each candidate, save the decision and export the CSV before closing the app. The prototype keeps decisions in the current session only.

An OpenAlex key is recommended. Set `OPENALEX_API_KEY` in your environment or enter it in the app. Google is optional and requires a SerpAPI key, supplied via `SERPAPI_KEY` or the app. Keys are sent to the respective services and are not included in the export. API calls send DOIs, titles or search terms to external services. Avoid using sensitive unpublished material without checking your agreements.

## R interface

```r
res <- linkedstudies::discover_links("10.1038/nature12373", limit = 25)
res$seed
res$candidates
res$log
```

To enable Google, pass `google = TRUE` and set `SERPAPI_KEY`, or supply `serpapi_key`. `openalex_key` can also be supplied directly. `limit` caps each search route, so the combined candidate count can exceed it.

## Discovery

- OpenAlex provides DOI metadata, title search, author-and-title search, and one-hop incoming and outgoing citations.
- Europe PMC provides DOI lookup and title search, including indexed preprints.
- Crossref provides deposited relations and update notices, including reverse lookups.
- DataCite provides registered related identifiers, including links to datasets.
- Optional Google search through SerpAPI adds web results. Google snippets are not treated as abstracts.

Results are deduplicated by DOI where available, then URL or title. Different URLs for the same document may remain separate. Metadata coverage varies, and reports without DOIs may be missed. Title-only Europe PMC search uses a quoted title, so it can miss reworded reports. Google results without DOIs remain URL-based candidates.

## Ranking

`score_links()` calculates token-frequency cosine similarity for titles and abstracts and Jaccard similarity for semicolon-separated author names. The score uses weights 0.45, 0.35 and 0.20, renormalised over available signals. Scores are deterministic for the supplied metadata. Missing signals are shown as NA. A high score requires at least two available signals and a score of 0.75 or higher. Scores from 0.45 are marked for review. Deposited relations are displayed first as “explicit link”. These thresholds are provisional.

Citation links and source-asserted relations are recorded separately. A relation may link a correction, version, dataset or other object. Citation alone does not demonstrate a shared study. Author matching currently uses normalised exact names and can miss variants. Reviewer decisions are required to establish the relationship.

## Limitations and testing

This is an unvalidated prototype. Search errors are recorded per route in `res$log`; “ok” means the request completed, including when it returned no results. A failed seed lookup stops that seed. The app has no persistent checkpoints or study clustering yet. CSV exports omit abstracts by default.

Test the discovery routes on a manually linked development set and a separate holdout. Measure recall of known links, precision at the review cutoff, and number of candidates per seed. Include unrelated papers by the same authors, reports with different outcomes and corrections. The 30 DOI supplementary-file validation set is not automatically a ground truth for study linkage.

Offline unit tests cover DOI normalisation and scoring. GitHub Actions runs R CMD check on Linux. Live API coverage and accuracy still need testing.


## Duplicate records and review exports

Use **Duplicate record** when a candidate is another bibliographic record of the
same document. The button saves the decision and advances to the next unreviewed
candidate. Check the DOI and document type first. A dataset, thesis or preprint
can have a very similar title while being a distinct output.

**Export accepted links** includes only Same study, Version and Correction or
retraction decisions. **Export all decisions** also includes duplicate records,
unrelated items and unreviewed candidates for audit purposes.

When Find candidates is clicked with the DOI box empty and no file uploaded, the app fills in the example DOI 10.1126/sciadv.adt4063 and searches it.


### Reviewing text overlap

The review pane highlights shared consecutive words in green in both records
(3 or more in titles, 10 or more in abstracts). Shared author-name words are
also highlighted. Matching ignores case and punctuation. The similarity table
appears below the records and review controls. Use **Undo last decision** to
restore the previous decision and notes in the current session.

Discovery requires at least one identical author-name word of two or more
letters. Initials alone do not qualify. Records with missing authors or no
shared name word are filtered out, including explicitly linked records.
Common name words can match different people, so review matches manually.
The search log reports how many candidates were removed.

The Shiny app displays the example DOI 10.1126/sciadv.adt4063 beside the DOI input. With no DOI entered and no file uploaded, the search button runs this example. Uploading a bibliography or entering a DOI changes the button label to “Find candidates”.
