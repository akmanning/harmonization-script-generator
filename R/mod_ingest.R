# Study ingestion tab (SPEC section 3.1): three acquisition paths (GCS
# button, NCBI button, local folder) feeding the shared ingest_study() core,
# with progress, a completion summary, a study picker, and re-ingest.
# Network/gsutil work is delegated to the milestone-1 fetch functions, which
# are dependency-injected so tests can mock them.

#' Study ingestion module UI
#' @param id module id
#' @return a tagList
#' @export
mod_ingest_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        4,
        bslib::card(
          bslib::card_header("A. Google workspace bucket (Terra)"),
          textInput(ns("gcs_bucket"), "Bucket / prefix", placeholder = "gs://fc-secure-.../dbgap/"),
          textInput(ns("gcs_accession"), "Study accession", placeholder = "phs000280.v9.p3"),
          actionButton(ns("gcs_list"), "List matching files", class = "btn-outline-primary btn-sm"),
          textOutput(ns("gcs_count")),
          actionButton(ns("gcs_fetch"), "Fetch & ingest", class = "btn-primary")
        )
      ),
      column(
        4,
        bslib::card(
          bslib::card_header("B. NCBI dbGaP public repository"),
          textInput(ns("ncbi_accession"), "Study accession", placeholder = "phs000280.v9.p3"),
          textInput(ns("ncbi_url"), "pheno_variable_summaries URL (editable)", width = "100%"),
          actionButton(ns("ncbi_list"), "List matching files", class = "btn-outline-primary btn-sm"),
          textOutput(ns("ncbi_count")),
          actionButton(ns("ncbi_fetch"), "Fetch & ingest", class = "btn-primary")
        )
      ),
      column(
        4,
        bslib::card(
          bslib::card_header("C. Local folder"),
          textInput(ns("local_dir"), "Folder containing the XMLs", width = "100%"),
          textInput(ns("local_accession"), "Study accession", placeholder = "phs000280.v9.p3"),
          actionButton(ns("local_ingest"), "Ingest folder", class = "btn-primary")
        )
      )
    ),
    uiOutput(ns("summary")),
    bslib::card(
      bslib::card_header("Ingested studies"),
      selectInput(ns("study"), "Active study", choices = character(0), width = "50%"),
      actionButton(ns("reingest"), "Re-ingest selected study (from its staging folder)",
                   class = "btn-outline-secondary btn-sm"),
      DT::DTOutput(ns("studies"))
    )
  )
}

#' Study ingestion module server
#'
#' @param id module id
#' @param state an [app_state()] list
#' @param fetchers injectable fetch/ingest functions (tests replace them with
#'   mocks): `gcs_list`, `gcs`, `ncbi_list`, `ncbi`, `local`
#' @return a list of reactives for tests: `last_summary`, `studies`
#' @export
mod_ingest_server <- function(id, state,
                              fetchers = list(
                                gcs_list = gcs_list_files,
                                gcs = gcs_fetch_and_ingest,
                                ncbi_list = ncbi_list_files,
                                ncbi = ncbi_fetch_and_ingest,
                                local = local_fetch_and_ingest
                              )) {
  moduleServer(id, function(input, output, session) {
    last_summary <- reactiveVal(NULL)
    gcs_matches <- reactiveVal(NULL)
    ncbi_matches <- reactiveVal(NULL)

    studies <- reactive({
      state$catalog_rev()
      notify_errors(list_studies()) %||% data.frame()
    })

    finish_ingest <- function(summary, accession) {
      last_summary(summary)
      state$catalog_rev(isolate(state$catalog_rev()) + 1L)
      state$active_study(accession)
      showNotification(paste0("Ingested ", accession, ": ",
                              summary$variables_indexed, " variables in ",
                              summary$datasets_found, " datasets."),
                       type = "message", duration = 8)
    }

    # ---- A. GCS -------------------------------------------------------------
    observeEvent(input$gcs_list, {
      req(nzchar(input$gcs_bucket), nzchar(input$gcs_accession))
      paths <- notify_errors({
        phs <- parse_phs_accession(trimws(input$gcs_accession))$phs
        fetchers$gcs_list(trimws(input$gcs_bucket), phs)
      })
      if (!is.null(paths)) gcs_matches(paths)
    })
    output$gcs_count <- renderText({
      if (is.null(gcs_matches())) return("")
      paste0(length(gcs_matches()), " matching files found - confirm with Fetch & ingest.")
    })
    observeEvent(input$gcs_fetch, {
      req(nzchar(input$gcs_bucket), nzchar(input$gcs_accession))
      accession <- trimws(input$gcs_accession)
      withProgress(message = paste("Fetching", accession, "from GCS"), value = 0.3, {
        summary <- notify_errors(fetchers$gcs(trimws(input$gcs_bucket), accession))
        incProgress(0.7)
        if (!is.null(summary)) finish_ingest(summary, accession)
      })
    })

    # ---- B. NCBI ------------------------------------------------------------
    observeEvent(input$ncbi_accession, {
      url <- tryCatch(ncbi_url_for_accession(trimws(input$ncbi_accession)), error = function(e) NULL)
      if (!is.null(url)) updateTextInput(session, "ncbi_url", value = url)
    })
    observeEvent(input$ncbi_list, {
      req(nzchar(input$ncbi_url), nzchar(input$ncbi_accession))
      files <- notify_errors(fetchers$ncbi_list(trimws(input$ncbi_url), trimws(input$ncbi_accession)))
      if (!is.null(files)) ncbi_matches(files)
    })
    output$ncbi_count <- renderText({
      if (is.null(ncbi_matches())) return("")
      paste0(length(ncbi_matches()), " matching files found - confirm with Fetch & ingest.")
    })
    observeEvent(input$ncbi_fetch, {
      req(nzchar(input$ncbi_url), nzchar(input$ncbi_accession))
      accession <- trimws(input$ncbi_accession)
      withProgress(message = paste("Fetching", accession, "from NCBI"), value = 0, {
        summary <- notify_errors(fetchers$ncbi(
          trimws(input$ncbi_url), accession,
          progress = function(done, total, filename) {
            setProgress(0.9 * done / total, detail = paste0(filename, " (", done, "/", total, ")"))
          }
        ))
        setProgress(1, detail = "parsing & indexing")
        if (!is.null(summary)) finish_ingest(summary, accession)
      })
    })

    # ---- C. Local folder ----------------------------------------------------
    observeEvent(input$local_ingest, {
      req(nzchar(input$local_dir), nzchar(input$local_accession))
      accession <- trimws(input$local_accession)
      withProgress(message = paste("Ingesting", accession, "from local folder"), value = 0.3, {
        summary <- notify_errors(fetchers$local(trimws(input$local_dir), accession))
        incProgress(0.7)
        if (!is.null(summary)) finish_ingest(summary, accession)
      })
    })

    # ---- completion summary --------------------------------------------------
    output$summary <- renderUI({
      s <- last_summary()
      if (is.null(s)) return(NULL)
      bslib::card(
        bslib::card_header("Ingestion summary"),
        tags$ul(
          tags$li(sprintf("Datasets found: %s", s$datasets_found)),
          tags$li(sprintf("Variables indexed: %s", format(s$variables_indexed, big.mark = ","))),
          tags$li(sprintf("Dict/report pairs matched: %s", s$paired)),
          tags$li(sprintf("Dict-only datasets: %s; report-only datasets: %s",
                          length(s$dict_only), length(s$report_only))),
          if (!is.null(s$files_downloaded)) {
            tags$li(sprintf("Files downloaded: %s (skipped, already staged: %s)",
                            s$files_downloaded, s$files_skipped_existing %||% 0))
          }
        ),
        if (length(s$warnings) > 0) {
          div(class = "alert alert-warning",
              tags$b(sprintf("%d warnings (unpaired/unparsed files):", length(s$warnings))),
              tags$ul(lapply(utils::head(s$warnings, 50), tags$li)))
        }
      )
    })

    # ---- study picker + re-ingest ---------------------------------------------
    observeEvent(studies(), {
      st <- studies()
      choices <- if (nrow(st) > 0) st$accession else character(0)
      updateSelectInput(session, "study", choices = choices,
                        selected = state$active_study() %||% (if (length(choices)) choices[1] else NULL))
    })
    observeEvent(input$study, {
      req(nzchar(input$study %||% ""))
      state$active_study(input$study)
    })

    output$studies <- DT::renderDT({
      st <- studies()
      if (nrow(st) == 0) {
        return(DT::datatable(data.frame(message = "No studies ingested yet."),
                             rownames = FALSE, selection = "none", options = list(dom = "t")))
      }
      DT::datatable(st, rownames = FALSE, selection = "none", options = list(dom = "t", scrollX = TRUE))
    })

    observeEvent(input$reingest, {
      st <- studies()
      req(nzchar(input$study %||% ""), nrow(st) > 0)
      row <- st[st$accession == input$study, , drop = FALSE]
      req(nrow(row) == 1, !is.na(row$staging_dir), nzchar(row$staging_dir))
      withProgress(message = paste("Re-ingesting", input$study), value = 0.3, {
        summary <- notify_errors(fetchers$local(row$staging_dir, input$study))
        incProgress(0.7)
        if (!is.null(summary)) finish_ingest(summary, input$study)
      })
    })

    list(last_summary = last_summary, studies = studies)
  })
}
