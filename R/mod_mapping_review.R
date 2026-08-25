# Mapping review tab (SPEC section 3.5): the mapping table grouped by dataset
# accession, filterable by source_type / dataset, target-coverage status for
# the selected exam, and the embedded variable search so gaps can be filled
# by inserting mapping rows directly from the catalog. Row construction
# delegates to mapping_row_from_detail(); coverage to
# coverage_status_for_exam(); re-validation to parse_mapping_csv() +
# validate_mapping() on the written-back working copy.

#' Mapping review module UI
#' @param id module id
#' @return a tagList
#' @export
mod_mapping_review_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("gate")),
    fluidRow(
      column(3, selectInput(ns("exam"), "Exam", choices = character(0))),
      column(5, checkboxGroupInput(ns("source_types"), "source_type filter", inline = TRUE,
                                   choices = SOURCE_TYPE_VALUES, selected = SOURCE_TYPE_VALUES)),
      column(4, selectInput(ns("dataset"), "Dataset filter", choices = c("All datasets" = "")))
    ),
    bslib::card(
      bslib::card_header("Mapping rows (grouped by dataset accession)"),
      DT::DTOutput(ns("rows"))
    ),
    bslib::card(
      bslib::card_header("Target coverage for this exam"),
      DT::DTOutput(ns("coverage"))
    ),
    bslib::card(
      bslib::card_header("Fill gaps from the catalog"),
      mod_variable_search_ui(ns("search"))
    )
  )
}

#' Mapping review module server
#' @param id module id
#' @param state an [app_state()] list
#' @return a list of reactives for tests: `current_mapping`
#' @export
mod_mapping_review_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    search <- mod_variable_search_server("search", state)
    pending_detail <- reactiveVal(NULL)

    output$gate <- renderUI({
      if (length(state$mappings()) == 0) {
        gate_message("Upload at least one mapping CSV first (Mapping upload tab).")
      }
    })

    observeEvent(state$mappings(), {
      exams <- names(state$mappings())
      exams <- exams[order(suppressWarnings(as.numeric(exams)))]
      updateSelectInput(session, "exam", choices = exams,
                        selected = if (isTRUE(input$exam %in% exams)) input$exam else
                          (if (length(exams)) exams[1] else NULL))
    })

    current_mapping <- reactive({
      exam <- input$exam
      if (is.null(exam) || !nzchar(exam)) return(NULL)
      state$mappings()[[exam]]
    })

    observeEvent(current_mapping(), {
      m <- current_mapping()
      req(m)
      datasets <- unique(trimws(m$parsed$data$dataset_accession))
      datasets <- datasets[!is.na(datasets) & nzchar(datasets)]
      updateSelectInput(session, "dataset", choices = c("All datasets" = "", sort(datasets)))
    })

    output$rows <- DT::renderDT({
      m <- current_mapping()
      req(m)
      data <- m$parsed$data
      if ("source_type" %in% names(data)) {
        keep <- is.na(data$source_type) | data$source_type %in% (input$source_types %||% SOURCE_TYPE_VALUES)
        data <- data[keep, , drop = FALSE]
      }
      if (nzchar(input$dataset %||% "")) {
        data <- data[!is.na(data$dataset_accession) & trimws(data$dataset_accession) == input$dataset, , drop = FALSE]
      }
      data <- data[order(data$dataset_accession, na.last = FALSE), , drop = FALSE]
      DT::datatable(
        data, rownames = FALSE, selection = "none", extensions = "RowGroup",
        options = list(pageLength = 25, dom = "ltip", scrollX = TRUE,
                       rowGroup = list(dataSrc = which(names(data) == "dataset_accession") - 1L),
                       order = list())
      )
    })

    output$coverage <- DT::renderDT({
      m <- current_mapping()
      definition <- state$definition()
      req(m, definition)
      status <- coverage_status_for_exam(m$parsed$data, definition, m$parsed$exam)
      DT::datatable(status, rownames = FALSE, selection = "none",
                    options = list(pageLength = 50, dom = "tip")) |>
        DT::formatStyle("status",
                        backgroundColor = DT::styleEqual(
                          COVERAGE_STATUSES,
                          c("#d4edda", "#d1ecf1", "#e2e3e5", "#fff3cd", "#f8d7da")
                        ))
    })

    # ---- insert a mapping row from the catalog detail panel ---------------------
    observeEvent(search$use_as_source(), {
      event <- search$use_as_source()
      req(event)
      m <- current_mapping()
      definition <- state$definition()
      if (is.null(m) || is.null(definition)) {
        showNotification("Select an exam (and load a definition) before inserting rows.", type = "warning")
        return()
      }
      pending_detail(event$detail)
      targets <- definition_names_for_exam(definition, m$parsed$exam)
      showModal(modalDialog(
        title = paste0("Use ", event$detail$variable$var_name, " as source"),
        selectInput(ns("insert_target"), "Target variable", choices = targets),
        selectInput(ns("insert_source_type"), "source_type",
                    choices = c("dbgap_variable", "helper")),
        textInput(ns("insert_note"), "Note (helper rows: name the derived target here)"),
        footer = tagList(modalButton("Cancel"),
                         actionButton(ns("insert_confirm"), "Insert row", class = "btn-primary"))
      ))
    })

    observeEvent(input$insert_confirm, {
      m <- current_mapping()
      definition <- state$definition()
      detail <- pending_detail()
      req(m, definition, detail)
      removeModal()

      updated <- notify_errors({
        target_names <- definition_names_for_exam(definition, m$parsed$exam)
        target_types <- vapply(definition$variables, function(v) v$type, character(1))
        row <- mapping_row_from_detail(
          detail,
          final_variable_name = input$insert_target,
          final_data_type = target_types[match(input$insert_target, target_names)],
          cohort_label = state$config()$project$cohort_label %||% NA_character_,
          source_type = input$insert_source_type,
          note = if (nzchar(input$insert_note %||% "")) input$insert_note else NA_character_
        )
        data <- rbind(m$parsed$data[, MAPPING_CSV_COLUMNS], row)
        # write back the working copy, then re-parse + re-validate: generation
        # reads the CSV from disk, so the file is always the source of truth
        readr::write_csv(data, m$path, na = "")
        parsed <- parse_mapping_csv(m$path)
        list(name = m$name, path = m$path, parsed = parsed,
             validation = validate_mapping(parsed, definition))
      })
      if (is.null(updated)) return()
      mappings <- state$mappings()
      mappings[[as.character(updated$parsed$exam)]] <- updated
      state$mappings(mappings)
      pending_detail(NULL)
      showNotification("Mapping row inserted and re-validated.", type = "message")
    })

    list(current_mapping = current_mapping)
  })
}
