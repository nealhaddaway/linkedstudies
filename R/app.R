#' Launch the local linked studies review app
#' @return A Shiny app object.
#' @export
linkedstudies_app <- function() {
  ui <- shiny::fluidPage(
    shiny::tags$head(shiny::tags$style(shiny::HTML("
      body{background:#f2f6f4;color:#203b34;font-family:system-ui,sans-serif}
      .container-fluid{max-width:1250px;padding:24px}
      .banner{background:#183f35;color:white;border-radius:15px;padding:22px;margin-bottom:18px}
      .banner h1{margin:0 0 5px;font-weight:650}
      .panel{background:white;border:1px solid #d6e3dc;border-radius:12px;padding:18px;margin-bottom:14px}
      .btn-primary{background:#176b55;border-color:#176b55}
      .muted{color:#526b62}.table{font-size:13px}
      mark.overlap{background:#bdebc9;color:#164a29;border-radius:3px;padding:0 1px}
      .record-text{white-space:pre-wrap;overflow-wrap:anywhere}
      .example-note{background:#e5f2eb;border-left:4px solid #176b55;border-radius:6px;padding:12px;margin:0 0 14px}
      .example-note a{color:#125843;text-decoration:underline;font-weight:600}
    "))),
    shiny::div(class = "banner", shiny::h1("Linked studies"),
      shiny::div("Discover and review candidate reports of the same study")),
    shiny::fluidRow(
      shiny::column(4, shiny::div(class = "panel",
        shiny::h3("Find candidates"),
        shiny::textAreaInput("dois", "DOIs, one per line", rows = 5,
          placeholder = "10.1234/example"),
        shiny::div(class = "example-note",
          shiny::strong("Try the example"),
          shiny::p("Leave the DOI field empty and upload no file to search for ",
            shiny::a("10.1126/sciadv.adt4063", href = "https://doi.org/10.1126/sciadv.adt4063",
              target = "_blank", rel = "noopener noreferrer"), ".")),
        shiny::fileInput("bibliography", "Or upload RIS or CSV",
          accept = c(".ris", ".txt", ".csv")),
        shiny::uiOutput("upload_summary"),
        shiny::numericInput("limit", "Results per search route", 25, min = 1, max = 100),
        shiny::checkboxInput("google", "Include Google via SerpAPI", FALSE),
        shiny::conditionalPanel("input.google",
          shiny::passwordInput("key", "SerpAPI key", value = "")),
        shiny::passwordInput("oa_key", "OpenAlex API key (optional)", value = ""),
        shiny::actionButton("search", "Find candidates for example DOI", class = "btn-primary"),
        shiny::hr(), shiny::downloadButton("export", "Export accepted links"),
        shiny::downloadButton("export_all", "Export all decisions"))),
      shiny::column(8, shiny::div(class = "panel",
        shiny::h3("Review candidates"),
        shiny::uiOutput("summary"), shiny::uiOutput("selectors"),
        shiny::uiOutput("detail"), shiny::uiOutput("review"),
        shiny::actionButton("undo", "Undo last decision"), shiny::hr(),
        shiny::h4("Similarity signals"), shiny::tableOutput("signals")),
        shiny::div(class = "panel", shiny::h3("Search log"), shiny::tableOutput("log"))))
  )
  server <- function(input, output, session) {
    state <- shiny::reactiveValues(rows = NULL, logs = NULL, seeds = NULL, focus = 1L, history = list())
    shiny::observe({
      example <- !nzchar(trimws(scalar(input$dois))) && is.null(input$bibliography)
      shiny::updateActionButton(session, "search",
        label = if (example) "Find candidates for example DOI" else "Find candidates")
    })
    uploaded <- shiny::reactive({
      f <- input$bibliography
      if (is.null(f)) return(NULL)
      ext <- tolower(sub("^.*[.]", "", f$name))
      tryCatch({
        if (ext == "csv") {
          tab <- utils::read.csv(f$datapath, check.names = FALSE, stringsAsFactors = FALSE)
          col <- which(tolower(names(tab)) == "doi")[1L]
          if (is.na(col)) stop("CSV must contain a doi column.")
          normalise_doi(tab[[col]])
        } else if (ext %in% c("ris", "txt")) {
          ris_dois(f$datapath)
        } else stop("Upload an RIS or CSV file.")
      }, error = function(e) structure(character(), error = conditionMessage(e)))
    })
    output$upload_summary <- shiny::renderUI({
      x <- uploaded()
      if (is.null(x)) return(NULL)
      if (!is.null(attr(x, "error"))) return(shiny::p(attr(x, "error")))
      shiny::p(paste(length(x), "records;", sum(!is.na(x)), "with valid DOIs;",
        sum(is.na(x)), "without a valid DOI."))
    })
    shiny::observeEvent(input$search, {
      raw <- resolve_doi_input(input$dois, !is.null(input$bibliography))
      d <- strsplit(raw, "[\\n,;]+")[[1L]]
      x <- uploaded()
      if (!is.null(attr(x, "error"))) {
        shiny::showNotification(attr(x, "error"), type = "error"); return()
      }
      if (length(x)) d <- c(d, x)
      d <- unique(normalise_doi(d)); d <- d[!is.na(d)]
      if (!length(d) || length(d) > 100L) {
        shiny::showNotification("Enter 1-100 valid unique DOIs.", type = "error"); return()
      }
      key <- if (nzchar(input$key %||% "")) input$key else Sys.getenv("SERPAPI_KEY")
      oak <- if (nzchar(input$oa_key %||% "")) input$oa_key else Sys.getenv("OPENALEX_API_KEY")
      if (isTRUE(input$google) && !nzchar(key)) {
        shiny::showNotification("Provide a SerpAPI key.", type = "error"); return()
      }
      rows <- list(); logs <- list(); seeds <- list()
      shiny::withProgress(message = "Searching metadata services", value = 0, {
        for (doi in d) {
          result <- tryCatch(discover_links(doi, input$limit, isTRUE(input$google), key, oak),
            error = function(e) e)
          if (inherits(result, "error")) {
            if (inherits(result, "linkedstudies_lookup_error") && !is.null(result$log)) {
              l <- result$log
              l$seed_doi <- doi
              logs[[length(logs)+1L]] <- l
            } else {
              logs[[length(logs)+1L]] <- data.frame(seed_doi = doi, route = "seed lookup",
                status = "failed", detail = safe_message(result, c(key, oak)))
            }
          } else {
            z <- result$candidates
            z$seed_doi <- rep(doi, nrow(z))
            z$seed_title <- rep(result$seed$title, nrow(z))
            z$decision <- rep("Unreviewed", nrow(z)); z$notes <- rep("", nrow(z))
            rows[[length(rows)+1L]] <- z
            l <- result$log; l$seed_doi <- doi; logs[[length(logs)+1L]] <- l
            seeds[[length(seeds)+1L]] <- result$seed
          }
          shiny::incProgress(1/length(d))
        }
      })
      state$focus <- 1L
      state$history <- list()
      state$rows <- if (length(rows)) do.call(rbind, rows) else NULL
      state$logs <- if (length(logs)) do.call(rbind, logs) else NULL
      state$seeds <- if (length(seeds)) do.call(rbind, seeds) else NULL
    })
    output$summary <- shiny::renderUI({
      r <- state$rows
      if (is.null(r)) return(shiny::p(class = "muted", "Search to populate the review queue."))
      shiny::p(paste(length(unique(r$seed_doi)), "seeds with candidates  / ", nrow(r),
        "candidate links  / ", sum(r$decision == "Unreviewed"), "unreviewed"))
    })
    output$selectors <- shiny::renderUI({
      r <- state$rows
      if (is.null(r) || !nrow(r)) return(NULL)
      labels <- paste(r$seed_doi, "|", ifelse(nzchar(r$type), r$type, "Type unknown"),
        "|", r$decision, "|", substr(r$title, 1, 90))
      shiny::selectInput("candidate", "Candidate record",
        choices = stats::setNames(seq_len(nrow(r)), labels),
        selected = shiny::isolate(state$focus))
    })
    shiny::observeEvent(input$candidate, {
      i <- suppressWarnings(as.integer(input$candidate))
      if (length(i) && !is.na(i)) state$focus <- i
    })
    selected <- shiny::reactive({
      i <- suppressWarnings(as.integer(input$candidate))
      r <- state$rows
      if (is.null(r) || !length(i) || is.na(i) || i < 1L || i > nrow(r)) return(NULL)
      i
    })
    output$signals <- shiny::renderTable({
      i <- selected(); if (is.null(i)) return(NULL)
      r <- state$rows[i, , drop = FALSE]
      r[, c("priority", "score", "title_similarity", "abstract_similarity", "author_jaccard",
        "relation", "citation", "source"), drop = FALSE]
    }, digits = 3)
    output$detail <- shiny::renderUI({
      i <- selected(); if (is.null(i)) return(NULL)
      r <- state$rows[i, , drop = FALSE]
      seed <- state$seeds[state$seeds$doi == r$seed_doi, , drop = FALSE]
      if (!nrow(seed)) return(NULL)
      titles <- highlight_passages(seed$title[1L], r$title, 3L)
      abstracts <- highlight_passages(seed$abstract[1L], r$abstract, 10L)
      authors <- highlight_authors(seed$authors[1L], r$authors)
      marked <- function(x, class = "record-text") shiny::div(class = class, shiny::HTML(x))
      shiny::tagList(
        shiny::p(class = "muted", "Green marks shared title passages of 3+ words, abstract passages of 10+ words, and overlapping author-name words. Matching ignores case and punctuation."),
        shiny::h4("Seed"), marked(titles[["seed"]], "record-text fw-bold"),
        marked(authors[["seed"]]), marked(abstracts[["seed"]]),
        shiny::h4("Candidate record"), marked(titles[["candidate"]], "record-text fw-bold"),
        shiny::p(paste("Type:", if (nzchar(r$type)) r$type else "Unknown",
          "| DOI:", if (!is.na(r$doi)) r$doi else "Not available", "| Source:", r$source)),
        marked(authors[["candidate"]]),
        if (grepl("^https?://", r$url)) shiny::a("Open source record", href = r$url,
          target = "_blank", rel = "noopener noreferrer"),
        marked(abstracts[["candidate"]]))
    })
    output$review <- shiny::renderUI({
      i <- selected(); if (is.null(i)) return(NULL)
      r <- state$rows[i, , drop = FALSE]
      shiny::tagList(shiny::actionButton("duplicate", "Duplicate record"),
        shiny::p(class = "muted", "Use for another record of the same document. This saves the decision and moves to the next unreviewed candidate."),
        shiny::selectInput("decision", "Review decision",
        c("Unreviewed", "Duplicate record", "Same study", "Version", "Correction or retraction", "Related only", "Unrelated", "Uncertain"),
        selected = r$decision), shiny::textInput("notes", "Notes", value = r$notes),
        shiny::actionButton("save", "Save decision"))
    })
    save_decision <- function(decision) {
      i <- selected(); if (is.null(i)) return()
      r <- state$rows
      state$history <- c(state$history, list(list(index = i, decision = r$decision[i], notes = r$notes[i])))
      r$decision[i] <- decision
      r$notes[i] <- input$notes %||% ""
      pending <- which(r$decision == "Unreviewed")
      after <- pending[pending > i]
      state$focus <- if (length(after)) after[1L] else if (length(pending)) pending[1L] else i
      state$rows <- r
      shiny::showNotification("Decision saved in this session.")
    }
    shiny::observeEvent(input$undo, {
      history <- state$history
      if (!length(history)) {
        shiny::showNotification("No decisions to undo.")
        return()
      }
      last <- history[[length(history)]]
      r <- state$rows
      r$decision[last$index] <- last$decision
      r$notes[last$index] <- last$notes
      state$history <- history[-length(history)]
      state$focus <- last$index
      state$rows <- r
      shiny::showNotification("Last decision undone.")
    })
    shiny::observeEvent(input$save, save_decision(input$decision))
    shiny::observeEvent(input$duplicate, save_decision("Duplicate record"))
    output$log <- shiny::renderTable(state$logs)
    output$export <- shiny::downloadHandler(filename = function() "linked_studies.csv",
      content = function(file) {
        r <- state$rows
        if (is.null(r)) r <- empty_records()
        r <- accepted_links(r)
        r$abstract <- NULL
        utils::write.csv(r, file, row.names = FALSE, na = "")
      })
    output$export_all <- shiny::downloadHandler(filename = function() "link_review_audit.csv",
      content = function(file) {
        r <- state$rows
        if (is.null(r)) r <- empty_records()
        r$abstract <- NULL
        utils::write.csv(r, file, row.names = FALSE, na = "")
      })
  }
  shiny::shinyApp(ui, server)
}

# Empty input without an upload uses the public example DOI.
resolve_doi_input <- function(text, uploaded) {
  value <- trimws(scalar(text))
  if (!nzchar(value) && !isTRUE(uploaded)) "10.1126/sciadv.adt4063" else value
}
