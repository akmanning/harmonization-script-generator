# Coverage report tab (SPEC section 3.8): the definition x exam status
# matrix (mapped / derived / constant / not available / missing), exportable
# as CSV - the "Harmonizing Information" starting point. Matrix construction
# delegates to coverage_matrix().

#' Coverage report module UI
#' @param id module id
#' @return a tagList
#' @export
mod_coverage_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("gate")),
    bslib::card(
      bslib::card_header("Target variable x exam coverage"),
      downloadButton(ns("export"), "Export CSV", class = "btn-sm"),
      DT::DTOutput(ns("matrix"))
    )
  )
}

#' Coverage report module server
#' @param id module id
#' @param state an [app_state()] list
#' @return a list of reactives for tests: `matrix`
#' @export
mod_coverage_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    matrix_data <- reactive({
      definition <- state$definition()
      mappings <- state$mappings()
      if (is.null(definition)) return(NULL)
      by_exam <- lapply(mappings, function(m) m$parsed$data)
      coverage_matrix(by_exam, definition)
    })

    output$gate <- renderUI({
      if (is.null(state$definition())) {
        gate_message("Load a harmonization definition first.")
      } else if (length(state$mappings()) == 0) {
        gate_message("No mappings uploaded yet - the matrix shows the definition only.")
      }
    })

    output$matrix <- DT::renderDT({
      m <- matrix_data()
      req(m)
      exam_cols <- grep("^exam_", names(m), value = TRUE)
      dt <- DT::datatable(m, rownames = FALSE, selection = "none",
                          options = list(pageLength = 50, dom = "tip", scrollX = TRUE))
      if (length(exam_cols) > 0) {
        dt <- DT::formatStyle(dt, exam_cols,
                              backgroundColor = DT::styleEqual(
                                COVERAGE_STATUSES,
                                c("#d4edda", "#d1ecf1", "#e2e3e5", "#fff3cd", "#f8d7da")
                              ))
      }
      dt
    })

    output$export <- downloadHandler(
      filename = function() {
        definition <- state$definition()
        sprintf("coverage_%s_v%s.csv",
                definition$harmonization$name, definition$harmonization$version)
      },
      content = function(file) {
        utils::write.csv(matrix_data(), file, row.names = FALSE)
      }
    )

    list(matrix = matrix_data)
  })
}
