# Mapping review tab (SPEC section 3.5): the mapping table grouped by dataset
# accession, filterable by source_type / dataset, and target-coverage status
# for the selected exam. Filling gaps from the catalog lives in the dedicated
# Gap Filler tab (milestone 11); the card here points there. Coverage
# delegates to coverage_status_for_exam().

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
      p("Gap filling moved to the dedicated ", tags$b("5. Gap filler"), " tab: pick a ",
        "category and exam, search the catalog into a multi-select basket, map the ",
        "basket to a gap (single- or multi-source), and adopt the resulting category ",
        "mapping into the study - it then shows up here for review.")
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

    list(current_mapping = current_mapping)
  })
}
