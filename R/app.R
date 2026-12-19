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
    "))),
    shiny::tags$script(shiny::HTML('
      (function() {
        var touched = false;
        function mark(e) {
          if (e.target && e.target.id === "dois" && !touched && window.Shiny) {
            touched = true;
            Shiny.setInputValue("dois_touched", true, {priority: "event"});
          }
        }
        document.addEventListener("focusin", mark);
        document.addEventListener("input", mark);
      })();
    ')),
    shiny::div(class = "banner", shiny::h1("Linked studies"),
      shiny::div("Discover and review candidate reports of the same study")),
    shiny::fluidRow(
      shiny::column(4, shiny::div(class = "panel",
        shiny::h3("Find candidates"),
        shiny::textAreaInput("dois", "DOIs, one per line", rows = 5,
          placeholder = "10.1234/example"),
        shiny::fileInput("bibliography", "Or upload RIS or CSV",
          accept = c(".ris", ".txt", ".csv")),
        shiny::uiOutput("upload_summary"),
        shiny::numericInput("limit", "Results per search route", 25, min = 1, max = 100),
        shiny::checkboxInput("google", "Include Google via SerpAPI", FALSE),
        shiny::conditionalPanel("input.google",
          shiny::passwordInput("key", "SerpAPI key", value = "")),
        shiny::passwordInput("oa_key", "OpenAlex API key (optional)", value = ""),
        shiny::actionButton("search", "Find candidates", class = "btn-primary"),
        shiny::hr(), shiny::downloadButton("export", "Export accepted links"),
        shiny::downloadButton("export_all", "Export all decisions"))),
      shiny::column(8, shiny::div(class = "panel",
        shiny::h3("Review candidates"),
        shiny::uiOutput("summary"), shiny::uiOutput("selectors"),
        shiny::tableOutput("signals"), shiny::uiOutput("detail"),
        shiny::uiOutput("review")),
        shiny::div(class = "panel", shiny::h3("Search log"), shiny::tableOutput("log"))))
  )
  server <- function(input, output, session) {
    state <- shiny::reactiveValues(rows = NULL, logs = NULL, seeds = NULL, focus = 1L)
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
      d <- strsplit(input$dois %||% "", "[\n,;]+")[[1L]]
      x <- uploaded()
      if (!is.null(attr(x, "error"))) {
        shiny::showNotification(attr(x, "error"), type = "error"); return()
      }
      if (should_use_example(input$dois, !is.null(input$bibliography), input$dois_touched)) {
        example <- "10.1126/sciadv.adt4063"
        shiny::updateTextAreaInput(session, "dois", value = example)
        d <- example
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
      shiny::tagList(shiny::h4("Seed"), shiny::strong(seed$title),
        shiny::p(seed$authors), shiny::p(seed$abstract),
        shiny::h4("Candidate record"), shiny::strong(r$title),
        shiny::p(paste("Type:", if (nzchar(r$type)) r$type else "Unknown",
          "| DOI:", if (!is.na(r$doi)) r$doi else "Not available", "| Source:", r$source)),
        shiny::p(r$authors),
        if (grepl("^https?://", r$url)) shiny::a("Open source record", href = r$url,
          target = "_blank", rel = "noopener noreferrer"),
        shiny::p(r$abstract))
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
      r$decision[i] <- decision
      r$notes[i] <- input$notes %||% ""
      pending <- which(r$decision == "Unreviewed")
      after <- pending[pending > i]
      state$focus <- if (length(after)) after[1L] else if (length(pending)) pending[1L] else i
      state$rows <- r
      shiny::showNotification("Decision saved in this session.")
    }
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

# Use the example only when the DOI box was never focused or edited.
should_use_example <- function(text, uploaded, touched) {
  !isTRUE(uploaded) && !isTRUE(touched) && !nzchar(trimws(scalar(text)))
}
