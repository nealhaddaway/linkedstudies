#' Launch the local linked studies review app
#' @return A Shiny app object.
#' @export
linkedstudies_app <- function() {
  serpapi_enabled <- FALSE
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
      .batch-bar{height:12px;background:#e0e9e4;border-radius:8px;overflow:hidden;margin:8px 0}
      .batch-fill{height:100%;background:#176b55}
      .batch-stats{display:flex;gap:8px;flex-wrap:wrap}
      .batch-stat{background:#eaf3ee;border-radius:7px;padding:8px 12px}
      .batch-controls .btn{margin:3px 2px}
      .queue-panel{max-height:340px;overflow:auto}
      .search-activity{display:flex;align-items:center;gap:10px;margin:12px 0;color:#176b55}
      .search-spinner{width:22px;height:22px;flex:0 0 22px;border:3px solid #cfe2d7;border-top-color:#176b55;border-radius:50%;animation:search-spin .8s linear infinite}
      @keyframes search-spin{to{transform:rotate(360deg)}}
      @media(prefers-reduced-motion:reduce){.search-spinner{animation:none;border-top-width:5px}}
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
        if (serpapi_enabled) shiny::tagList(
          shiny::checkboxInput("google", "Include Google via SerpAPI", FALSE),
          shiny::conditionalPanel("input.google",
            shiny::passwordInput("key", "SerpAPI key", value = ""))),
        shiny::passwordInput("oa_key", "OpenAlex API key (optional)", value = ""),
        shiny::actionButton("search", "Find candidates for example DOI", class = "btn-primary"),
        shiny::uiOutput("search_activity"),
        shiny::hr(), shiny::h4("Save and restore"),
        shiny::downloadButton("checkpoint", "Save checkpoint"),
        shiny::fileInput("restore", "Load checkpoint", accept = ".rds"),
        shiny::p(class = "muted", "Save a checkpoint to resume in another session. API keys are never saved."),
        shiny::hr(), shiny::downloadButton("export", "Export accepted links"),
        shiny::downloadButton("export_all", "Export all decisions"))),
      shiny::column(8, shiny::div(class = "panel",
        shiny::h3("Batch progress"), shiny::uiOutput("batch_progress"),
        shiny::div(class = "batch-controls",
          shiny::actionButton("pause_batch", "Pause after current DOI"),
          shiny::actionButton("resume_batch", "Resume pending"),
          shiny::actionButton("retry_all", "Retry failed / partial")),
        shiny::uiOutput("retry_picker"),
        shiny::downloadButton("queue_export", "Export DOI status CSV"),
        shiny::tags$details(shiny::tags$summary("DOI status queue"),
          shiny::div(class = "queue-panel", shiny::tableOutput("queue_table")))),
      shiny::div(class = "panel",
        shiny::h3("Review candidates"),
        shiny::actionButton("next_unreviewed", "Next unreviewed candidate"),
        shiny::uiOutput("summary"), shiny::uiOutput("selectors"),
        shiny::uiOutput("detail"), shiny::uiOutput("review"),
        shiny::hr(), shiny::h4("Similarity signals"), shiny::tableOutput("signals"),
        shiny::hr(), shiny::h4("Decision table"),
        shiny::p(class = "muted", "Edit any decision in the table. Choose Unreviewed to undo it."),
        shiny::checkboxInput("reviewed_only", "Show reviewed decisions only", FALSE),
        shiny::uiOutput("decision_table"),
        shiny::actionButton("prev_page", "Previous"), shiny::textOutput("page_info", inline = TRUE),
        shiny::actionButton("next_page", "Next")),
        shiny::div(class = "panel", shiny::h3("Search log"), shiny::tableOutput("log"))))
  )
  server <- function(input, output, session) {
    state <- shiny::reactiveValues(batch = NULL, running = FALSE, credentials = NULL,
      focus = NA_integer_, seed_focus = "", nav = 0L, page = 1L, pending_batch = NULL)
    runner <- new.env(parent = emptyenv())
    runner$armed <- FALSE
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
    credentials <- function(google) {
      key <- if (nzchar(input$key %||% "")) input$key else Sys.getenv("SERPAPI_KEY")
      oak <- if (nzchar(input$oa_key %||% "")) input$oa_key else Sys.getenv("OPENALEX_API_KEY")
      if (isTRUE(google) && !nzchar(key)) {
        shiny::showNotification("Provide a SerpAPI key.", type = "error")
        return(NULL)
      }
      list(key = key, oak = oak)
    }
    start_batch <- function(batch) {
      cred <- credentials(batch$settings$google)
      if (is.null(cred)) return(FALSE)
      state$credentials <- cred
      state$batch <- batch
      state$focus <- NA_integer_
      state$seed_focus <- batch$queue$doi[1L]
      state$nav <- state$nav + 1L
      state$page <- 1L
      state$running <- any(batch$queue$status == "Pending")
      TRUE
    }
    shiny::observeEvent(input$search, {
      if (isTRUE(state$running)) {
        shiny::showNotification("Pause the current batch first.", type = "warning"); return()
      }
      raw <- resolve_doi_input(input$dois, !is.null(input$bibliography))
      d <- strsplit(raw, "[\\n,;]+")[[1L]]
      x <- uploaded()
      if (!is.null(attr(x, "error"))) {
        shiny::showNotification(attr(x, "error"), type = "error"); return()
      }
      if (length(x)) d <- c(d, x)
      d <- unique(normalise_doi(d)); d <- d[!is.na(d)]
      if (!length(d)) {
        shiny::showNotification("Enter at least one valid DOI.", type = "error"); return()
      }
      limit <- suppressWarnings(as.integer(input$limit))
      if (length(limit) != 1L || is.na(limit) || limit < 1L || limit > 100L) {
        shiny::showNotification("Results per route must be 1-100.", type = "error"); return()
      }
      google <- serpapi_enabled && isTRUE(input$google)
      if (is.null(credentials(google))) return()
      batch <- new_batch(d, limit, google)
      if (!is.null(state$batch)) {
        state$pending_batch <- batch
        shiny::showModal(shiny::modalDialog(
          "Starting a new search replaces the current session. Save a checkpoint first if you want to keep it.",
          title = "Start a new batch?", footer = shiny::tagList(shiny::modalButton("Cancel"),
            shiny::actionButton("confirm_new", "Start new batch", class = "btn-primary"))))
      } else start_batch(batch)
    })
    shiny::observeEvent(input$confirm_new, {
      if (!is.null(state$pending_batch) && !isTRUE(state$running)) start_batch(state$pending_batch)
      state$pending_batch <- NULL
      shiny::removeModal()
    })
    # Process one DOI per event-loop turn. Pausing takes effect after that DOI.
    shiny::observe({
      if (!isTRUE(state$running)) {
        runner$armed <- FALSE
        return()
      }
      shiny::invalidateLater(250, session)
      # Flush the activity indicator before starting a blocking request.
      if (!runner$armed) {
        runner$armed <- TRUE
        return()
      }
      shiny::isolate({
        b <- state$batch
        if (is.null(b) || !any(b$queue$status == "Pending")) {
          state$running <- FALSE
        } else {
          cred <- state$credentials
          current <- b$queue$doi[which(b$queue$status == "Pending")[1L]]
          state$batch <- batch_step(b, key = cred$key, oak = cred$oak)
          if (identical(current, state$seed_focus)) {
            r <- state$batch$rows
            idx <- if (is.null(r)) integer() else which(r$seed_doi == current)
            if (is.na(state$focus) && length(idx)) state$focus <- idx[1L]
            state$nav <- state$nav + 1L
          }
          if (!any(state$batch$queue$status == "Pending")) {
            state$running <- FALSE
            shiny::showNotification("Batch finished. Review candidates and save a checkpoint.")
          }
        }
      })
    })
    shiny::observeEvent(input$pause_batch, {
      state$running <- FALSE
      shiny::showNotification("Paused. The current DOI finishes before pausing.")
    })
    resume_pending <- function() {
      b <- state$batch
      if (is.null(b) || !any(b$queue$status == "Pending") || isTRUE(state$running)) return()
      cred <- credentials(b$settings$google)
      if (is.null(cred)) return()
      state$credentials <- cred
      state$running <- TRUE
    }
    shiny::observeEvent(input$resume_batch, resume_pending())
    shiny::observeEvent(input$retry_all, {
      if (is.null(state$batch) || isTRUE(state$running)) return()
      state$batch <- queue_retry(state$batch)
      resume_pending()
    })
    output$retry_picker <- shiny::renderUI({
      b <- state$batch
      if (is.null(b)) return(NULL)
      d <- b$queue$doi[b$queue$status %in% c("Failed", "Partial")]
      if (!length(d)) return(NULL)
      shiny::tagList(shiny::selectInput("retry_doi", "Retry one DOI", d),
        shiny::actionButton("retry_one", "Retry selected DOI"))
    })
    shiny::observeEvent(input$retry_one, {
      if (is.null(state$batch) || isTRUE(state$running) || is.null(input$retry_doi)) return()
      state$batch <- queue_retry(state$batch, input$retry_doi)
      resume_pending()
    })
    output$search_activity <- shiny::renderUI({
      if (!isTRUE(state$running)) return(NULL)
      shiny::div(class = "search-activity", role = "status", "aria-live" = "polite",
        shiny::span(class = "search-spinner", "aria-hidden" = "true"),
        shiny::span("Searching metadata services..."))
    })
    output$batch_progress <- shiny::renderUI({
      b <- state$batch
      if (is.null(b)) return(shiny::p(class = "muted", "Start a search or load a checkpoint."))
      q <- b$queue
      counts <- table(factor(q$status, levels = c("Pending", "Completed", "Partial", "Failed")))
      done <- sum(q$status != "Pending")
      pct <- round(100 * done / nrow(q))
      shiny::tagList(
        shiny::p(paste(if (isTRUE(state$running)) "Searching" else "Stopped",
          "|", done, "of", nrow(q), "DOIs processed")),
        shiny::div(class = "batch-bar", shiny::div(class = "batch-fill", style = paste0("width:", pct, "%"))),
        shiny::div(class = "batch-stats", lapply(seq_along(counts), function(i)
          shiny::div(class = "batch-stat", shiny::strong(counts[i]), names(counts)[i]))),
        if (!is.null(b$rows)) shiny::p(paste(nrow(b$rows), "candidates |",
          sum(b$rows$decision != "Unreviewed"), "reviewed")))
    })
    output$queue_table <- shiny::renderTable({
      b <- state$batch
      if (!is.null(b)) b$queue
    })
    output$queue_export <- shiny::downloadHandler(filename = function() "doi_status.csv",
      content = function(file) {
        if (is.null(state$batch)) stop("No batch to export.")
        utils::write.csv(state$batch$queue, file, row.names = FALSE, na = "")
      })
    output$checkpoint <- shiny::downloadHandler(filename = function() "linkedstudies_checkpoint.rds",
      content = function(file) {
        if (is.null(state$batch)) stop("No batch to save.")
        saveRDS(state$batch, file)
      })
    shiny::observeEvent(input$restore, {
      if (isTRUE(state$running)) {
        shiny::showNotification("Pause the current batch before loading a checkpoint.", type = "warning"); return()
      }
      b <- tryCatch(readRDS(input$restore$datapath), error = function(e) NULL)
      if (!isTRUE(tryCatch(valid_batch(b), error = function(e) FALSE))) {
        shiny::showNotification("Invalid or unsupported checkpoint.", type = "error"); return()
      }
      if (!is.null(state$batch)) {
        state$pending_batch <- NULL
        state$pending_restore <- b
        shiny::showModal(shiny::modalDialog("Loading replaces the current session. Save it first if needed.",
          title = "Load checkpoint?", footer = shiny::tagList(shiny::modalButton("Cancel"),
            shiny::actionButton("confirm_restore", "Load checkpoint"))))
      } else restore_batch(b)
    })
    restore_batch <- function(b) {
      google_disabled <- !serpapi_enabled && isTRUE(b$settings$google)
      if (google_disabled) b$settings$google <- FALSE
      b <- upgrade_batch(b)
      state$batch <- b
      state$running <- FALSE
      state$credentials <- NULL
      state$focus <- if (!is.null(b$rows) && nrow(b$rows)) 1L else NA_integer_
      state$seed_focus <- if (!is.na(state$focus)) b$rows$seed_doi[1L] else b$queue$doi[1L]
      state$nav <- state$nav + 1L
      state$page <- 1L
      shiny::updateNumericInput(session, "limit", value = b$settings$limit)
      if (serpapi_enabled) shiny::updateCheckboxInput(session, "google", value = b$settings$google)
      if (google_disabled) shiny::showNotification("SerpAPI is temporarily disabled. Resumed searches will skip Google.", type = "warning")
      shiny::showNotification("Checkpoint loaded. Resume pending DOIs when ready.")
    }
    shiny::observeEvent(input$confirm_restore, {
      if (!is.null(state$pending_restore) && !isTRUE(state$running)) restore_batch(state$pending_restore)
      state$pending_restore <- NULL
      shiny::removeModal()
    })
    output$summary <- shiny::renderUI({
      b <- state$batch
      if (is.null(b) || is.null(b$rows) || !nrow(b$rows))
        return(shiny::p(class = "muted", "Candidates will appear here as DOIs are processed."))
      r <- b$rows
      shiny::p(paste(length(unique(r$seed_doi)), "seeds with candidates /", nrow(r),
        "candidates /", sum(r$decision == "Unreviewed"), "unreviewed"))
    })
    output$selectors <- shiny::renderUI({
      state$nav
      b <- shiny::isolate(state$batch)
      if (is.null(b)) return(NULL)
      seed <- shiny::isolate(state$seed_focus)
      shiny::tagList(shiny::selectInput("seed_choice", "Seed DOI", b$queue$doi, selected = seed),
        {
          r <- b$rows
          idx <- if (is.null(r)) integer() else which(r$seed_doi == seed)
          if (!length(idx)) shiny::p("No candidates for this DOI yet.") else {
            labels <- paste(r$decision[idx], "|", substr(r$title[idx], 1, 100))
            shiny::selectInput("candidate", "Candidate record",
              choices = stats::setNames(idx, labels), selected = shiny::isolate(state$focus))
          }
        })
    })
    focus_candidate <- function(i) {
      b <- state$batch
      if (is.null(b) || is.null(b$rows) || length(i) != 1L || is.na(i) ||
          i < 1L || i > nrow(b$rows)) return()
      state$focus <- i
      state$seed_focus <- b$rows$seed_doi[i]
      state$nav <- state$nav + 1L
    }
    shiny::observeEvent(input$seed_choice, {
      seed <- input$seed_choice
      if (identical(seed, state$seed_focus) || is.null(state$batch) ||
          !seed %in% state$batch$queue$doi) return()
      state$seed_focus <- seed
      r <- state$batch$rows
      idx <- if (is.null(r)) integer() else which(r$seed_doi == seed)
      state$focus <- if (length(idx)) idx[1L] else NA_integer_
      state$nav <- state$nav + 1L
    })
    shiny::observeEvent(input$candidate, {
      i <- suppressWarnings(as.integer(input$candidate))
      r <- if (is.null(state$batch)) NULL else state$batch$rows
      if (!is.null(r) && length(i) == 1L && !is.na(i) && i >= 1L && i <= nrow(r) &&
          identical(r$seed_doi[i], state$seed_focus)) state$focus <- i
    })
    shiny::observeEvent(input$next_unreviewed, {
      r <- if (is.null(state$batch)) NULL else state$batch$rows
      if (is.null(r)) return()
      pending <- which(r$decision == "Unreviewed")
      if (!length(pending)) {
        shiny::showNotification("No unreviewed candidates."); return()
      }
      after <- if (is.na(state$focus)) pending else pending[pending > state$focus]
      focus_candidate(if (length(after)) after[1L] else pending[1L])
    })
    selected <- shiny::reactive({
      r <- if (is.null(state$batch)) NULL else state$batch$rows
      i <- state$focus
      if (is.null(r) || length(i) != 1L || is.na(i) || i < 1L || i > nrow(r)) return(NULL)
      i
    })
    output$signals <- shiny::renderTable({
      i <- selected(); if (is.null(i)) return(NULL)
      r <- state$batch$rows[i, , drop = FALSE]
      r[, c("priority", "score", "title_similarity", "abstract_similarity", "author_jaccard",
        "relation", "citation", "source"), drop = FALSE]
    }, digits = 3)
    output$detail <- shiny::renderUI({
      i <- selected(); if (is.null(i)) return(NULL)
      r <- state$batch$rows[i, , drop = FALSE]
      seed <- state$batch$seeds[state$batch$seeds$doi == r$seed_doi, , drop = FALSE]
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
      state$nav
      i <- shiny::isolate(selected()); if (is.null(i)) return(NULL)
      r <- shiny::isolate(state$batch$rows[i, , drop = FALSE])
      shiny::tagList(shiny::selectInput("decision", "Review decision",
        review_decisions(),
        selected = r$decision),
        shiny::conditionalPanel("input.decision === 'Same study'",
          shiny::selectInput("same_type", "Document type",
            choices = c("Select a document type" = "", same_study_types()),
            selected = r$same_study_type),
          shiny::conditionalPanel("input.same_type === 'Other (please specify)'",
            shiny::textInput("same_other", "Please specify", value = r$same_study_other))),
        shiny::textInput("notes", "Notes", value = r$notes),
        shiny::actionButton("save", "Save decision"))
    })
    save_decision <- function(decision) {
      i <- selected(); if (is.null(i)) return()
      r <- state$batch$rows
      type <- if (identical(decision, "Same study")) scalar(input$same_type) else ""
      other <- if (identical(type, "Other (please specify)")) trimws(scalar(input$same_other)) else ""
      if (identical(decision, "Same study") && !valid_same_type(type, other)) {
        shiny::showNotification("Select a document type and specify Other if needed.", type = "warning")
        return()
      }
      r$decision[i] <- decision
      r$same_study_type[i] <- type
      r$same_study_other[i] <- other
      r$notes[i] <- input$notes %||% ""
      pending <- which(r$decision == "Unreviewed")
      after <- pending[pending > i]
      state$batch$rows <- r
      focus_candidate(if (length(after)) after[1L] else if (length(pending)) pending[1L] else i)
      shiny::showNotification("Decision saved in this session.")
    }
    shiny::observeEvent(input$save, save_decision(input$decision))
    table_indices <- shiny::reactive({
      r <- if (is.null(state$batch)) NULL else state$batch$rows
      if (is.null(r)) return(integer())
      if (isTRUE(input$reviewed_only)) which(r$decision != "Unreviewed") else seq_len(nrow(r))
    })
    page_size <- 20L
    shiny::observeEvent(input$reviewed_only, { state$page <- 1L }, ignoreInit = TRUE)
    shiny::observeEvent(input$prev_page, { state$page <- max(1L, state$page - 1L) })
    shiny::observeEvent(input$next_page, {
      state$page <- min(max(1L, ceiling(length(table_indices()) / page_size)), state$page + 1L)
    })
    output$page_info <- shiny::renderText({
      n <- length(table_indices())
      pages <- max(1L, ceiling(n / page_size))
      paste("Page", min(state$page, pages), "of", pages, "|", n, "records")
    })
    output$decision_table <- shiny::renderUI({
      r <- if (is.null(state$batch)) NULL else state$batch$rows
      idx <- table_indices()
      if (is.null(r) || !length(idx)) return(shiny::p("No decisions to display."))
      page <- min(state$page, max(1L, ceiling(length(idx) / page_size)))
      idx <- idx[seq_along(idx) > (page - 1L) * page_size & seq_along(idx) <= page * page_size]
      rows <- lapply(idx, function(i) {
        opts <- lapply(review_decisions(), function(d) {
          if (identical(d, r$decision[i])) shiny::tags$option(value = d, selected = "selected", d)
          else shiny::tags$option(value = d, d)
        })
        shiny::tags$tr(
          shiny::tags$td(r$seed_doi[i]),
          shiny::tags$td(if (is.na(r$doi[i])) "Not available" else r$doi[i]),
          shiny::tags$td(r$title[i]),
          shiny::tags$td(if (r$decision[i] == "Same study") {
            if (nzchar(r$same_study_type[i])) {
              paste(c(r$same_study_type[i], if (nzchar(r$same_study_other[i])) r$same_study_other[i]), collapse = " - ")
            } else "Type needed"
          } else ""),
          shiny::tags$td(shiny::tags$select(class = "form-control",
            "aria-label" = paste("Decision for candidate", i),
            onchange = sprintf("Shiny.setInputValue('decision_edit', {index: %d, value: this.value}, {priority: 'event'});", i),
            opts)))
      })
      shiny::div(style = "overflow-x:auto;", shiny::tags$table(class = "table table-striped",
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Seed DOI"),
          shiny::tags$th("Candidate DOI"), shiny::tags$th("Candidate title"), shiny::tags$th("Document type"), shiny::tags$th("Decision"))),
        shiny::tags$tbody(rows)))
    })
    shiny::observeEvent(input$decision_edit, {
      edit <- input$decision_edit
      i <- suppressWarnings(as.integer(edit$index))
      r <- state$batch$rows
      if (is.null(r) || length(i) != 1L || is.na(i) || i < 1L || i > nrow(r) ||
          length(edit$value) != 1L || !edit$value %in% review_decisions()) return()
      r$decision[i] <- edit$value
      if (edit$value != "Same study") {
        r$same_study_type[i] <- ""
        r$same_study_other[i] <- ""
      }
      state$batch$rows <- r
      if (edit$value == "Same study" && !nzchar(r$same_study_type[i])) {
        focus_candidate(i)
        shiny::showNotification("Choose the document type in the review panel.", type = "warning")
      } else {
        if (identical(i, state$focus)) state$nav <- state$nav + 1L
        shiny::showNotification("Decision updated.")
      }
    })
    output$log <- shiny::renderTable({ if (!is.null(state$batch)) state$batch$logs })
    output$export <- shiny::downloadHandler(filename = function() "linked_studies.csv",
      content = function(file) {
        r <- if (is.null(state$batch)) NULL else state$batch$rows
        if (is.null(r)) r <- empty_records()
        r <- accepted_links(r)
        r$abstract <- NULL
        utils::write.csv(r, file, row.names = FALSE, na = "")
      })
    output$export_all <- shiny::downloadHandler(filename = function() "link_review_audit.csv",
      content = function(file) {
        r <- if (is.null(state$batch)) NULL else state$batch$rows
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

review_decisions <- function() {
  c("Unreviewed", "Duplicate record", "Same study", "Version", "Correction or retraction",
    "Related only", "Unrelated", "Uncertain")
}

same_study_types <- function() {
  c("Registered report/protocol", "Thesis/dissertation", "Dataset", "Preprint",
    "Supplementary file(s)", "Report", "Other (please specify)")
}

valid_same_type <- function(type, other = "") {
  length(type) == 1L && !is.na(type) && type %in% same_study_types() &&
    (type != "Other (please specify)" || (length(other) == 1L && !is.na(other) && nzchar(trimws(other))))
}
