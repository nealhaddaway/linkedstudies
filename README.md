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


## Review decisions and exports

Choose **Duplicate record** in the review dropdown for another bibliographic
record of the same document. Save the decision to advance to the next
unreviewed candidate. Distinct outputs can have similar titles.

The **Decision table** lets you change any decision directly. Choose
**Unreviewed** to undo it. Use the reviewed-only filter and page controls to
navigate larger searches. Changes are held in the current session. Export
before closing the app.

**Export accepted links** includes Same study, Version and Correction or
retraction. **Export all decisions** includes duplicates, unrelated items
and unreviewed candidates for audit purposes.

With the DOI box empty and no file uploaded, the app searches the example DOI
10.1126/sciadv.adt4063.

### Reviewing text overlap

The review pane highlights shared consecutive words in green in both records
(3 or more in titles, 10 or more in abstracts). Shared author-name words are
also highlighted. Matching ignores case and punctuation. The similarity table
appears below the records and review controls. Edit decisions in the table below the similarity signals.

Discovery requires at least one identical author-name word of two or more
letters. Initials alone do not qualify. Records with missing authors or no
shared name word are filtered out, including explicitly linked records.
Common name words can match different people, so review matches manually.
The search log reports how many candidates were removed.


## Multi-DOI batches

Paste DOIs or upload RIS/CSV to start a sequential batch. The DOI status queue
shows pending, completed, partial and failed searches, with attempt counts.
A partial search returned seed metadata but at least one route was unavailable.
Pause takes effect after the current DOI finishes. Resume processes pending DOIs.
Retry one DOI or all failed/partial DOIs from the queue. Existing decisions are
retained when matching candidates are found again; previously found candidates
are retained as well.

Navigate by seed DOI, or use **Next unreviewed candidate** to move across seeds.
The decision table remains editable. Export accepted links, all decisions or the
DOI status CSV as needed.

Use **Save checkpoint** to download an RDS snapshot of the queue, results,
decisions, notes and search settings. Load it in a later session and click
**Resume pending**. API keys are excluded and must be supplied again if needed.
Checkpoint files can contain abstracts and review notes; store them securely.
Only load checkpoints from trusted sources. Searches run one DOI at a time
and the interface may be briefly unresponsive during requests. Large batches
can take substantial time. If a checkpoint exceeds Shiny's upload limit,
set `options(shiny.maxRequestSize = 100 * 1024^2)` before launching the app
(adjust the size to suit your file).

### Document types

When reviewing a **Same study** decision, select the document type below the
review decision. **Other (please specify)** also opens a text field. Saving
requires a type and, for Other, a description. The decision table shows the
selected type. When setting Same study in the table, complete the type in the
review panel. Exports and checkpoints include `same_study_type` and
`same_study_other`. Older checkpoints load with empty type fields.

The Shiny app displays a search activity spinner while a batch runs. SerpAPI
controls are temporarily hidden and app searches omit Google. Loading a checkpoint
that used Google retains its results and disables Google for pending searches,
with a notification. The R discovery function still supports SerpAPI.
