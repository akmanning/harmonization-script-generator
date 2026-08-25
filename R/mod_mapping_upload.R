# Mapping upload & validation tab (SPEC section 3.4): upload one or more exam
# mapping CSVs, run the section-4.3 validation suite against the active
# definition + ingested catalog, render the structured findings with severity
# filtering, and offer a blank template generated from the active definition.
# Parsing/validation delegate to parse_mapping_csv() / validate_mapping();
# templates to write_blank_mapping_template().

#' Mapping upload module UI
#' @param id module id
#' @return a tagList
#' @export
mod_mapping_upload_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        6,
        bslib::card(
          bslib::card_header("Upload exam mapping CSVs"),
          uiOutput(ns("gate")),
          fileInput(ns("files"), "Mapping CSVs (exam inferred from each filename)",
                    multiple = TRUE, accept = ".csv"),
          uiOutput(ns("upload_summary"))
        )
      ),
      column(
        6,
        bslib::card(
          bslib::card_header("Blank mapping template (from the active definition)"),
          numericInput(ns("template_exam"), "Exam number", value = 1, min = 1, step = 1),
          downloadButton(ns("template_download"), "Download blank template", class = "btn-sm")
        )
      )
    ),
    bslib::card(
      bslib::card_header("Validation findings"),
      checkboxGroupInput(ns("severities"), NULL, inline = TRUE,
                         choices = MAPPING_FINDING_SEVERITIES,
                         selected = MAPPING_FINDING_SEVERITIES),
      DT::DTOutput(ns("findings"))
    )
  )
}

#' Mapping upload module server
#' @param id module id
#' @param state an [app_state()] list
#' @return a list of reactives for tests: `mappings`, `all_findings`
#' @export
mod_mapping_upload_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    # Working copies live for the session; parse_mapping_csv() infers the exam
    # from the *original* filename, so uploads are staged under their own names.
    work_dir <- file.path(tempdir(), paste0("hsgen_mappings_", session$token))
    dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)

    output$gate <- renderUI({
      if (is.null(state$definition())) {
        gate_message("Load a harmonization definition first (Project setup or Target editor).")
      } else if (is.null(state$active_study())) {
        gate_message("Note: no study ingested yet - catalog checks will report every accession as missing.")
      }
    })

    observeEvent(input$files, {
      definition <- state$definition()
      if (is.null(definition)) {
        showNotification("Cannot validate: load a harmonization definition first.", type = "error")
        return()
      }
      mappings <- state$mappings()
      for (i in seq_len(nrow(input$files))) {
        name <- input$files$name[i]
        staged <- file.path(work_dir, name)
        file.copy(input$files$datapath[i], staged, overwrite = TRUE)
        entry <- notify_errors({
          parsed <- parse_mapping_csv(staged)
          if (is.na(parsed$exam)) {
            stop("Could not infer an exam number from '", name,
                 "' - include 'Exam_<N>' in the filename.", call. = FALSE)
          }
          list(
            name = name, path = staged, parsed = parsed,
            validation = validate_mapping(parsed, definition)
          )
        })
        if (!is.null(entry)) mappings[[as.character(entry$parsed$exam)]] <- entry
      }
      state$mappings(mappings)
    })

    all_findings <- reactive({
      mappings <- state$mappings()
      if (length(mappings) == 0) return(empty_findings())
      do.call(rbind, lapply(mappings, function(m) m$validation$findings))
    })

    output$upload_summary <- renderUI({
      mappings <- state$mappings()
      if (length(mappings) == 0) return(NULL)
      exams <- names(mappings)[order(suppressWarnings(as.numeric(names(mappings))))]
      tags$ul(lapply(exams, function(exam) {
        m <- mappings[[exam]]
        counts <- summarize_findings(m$validation$findings)
        tags$li(
          sprintf("Exam %s (%s): %d rows - %s; %d errors, %d warnings, %d info",
                  exam, m$name, nrow(m$parsed$data),
                  if (m$validation$valid) "PASS" else "FAIL",
                  counts[["error"]], counts[["warning"]], counts[["info"]]),
          class = if (m$validation$valid) "text-success" else "text-danger"
        )
      }))
    })

    output$findings <- DT::renderDT({
      findings <- all_findings()
      findings <- findings[findings$severity %in% (input$severities %||% character(0)), , drop = FALSE]
      if (nrow(findings) == 0) {
        return(DT::datatable(data.frame(message = "No findings at the selected severities."),
                             rownames = FALSE, selection = "none", options = list(dom = "t")))
      }
      findings_datatable(findings)
    })

    output$template_download <- downloadHandler(
      filename = function() sprintf("mapping_template_exam%s.csv", input$template_exam),
      content = function(file) {
        req(state$definition())
        config <- state$config()
        write_blank_mapping_template(
          state$definition(), input$template_exam, file,
          accession = config$project$study_accession %||% NA_character_,
          cohort_label = config$project$cohort_label %||% NA_character_
        )
      }
    )

    list(mappings = state$mappings, all_findings = all_findings)
  })
}
