# Reusable variable search + var_report detail panel (SPEC section 3, Target
# editor tab; embedded in both the Target editor and Mapping review tabs).
# All lookups delegate to search_variables() / get_variable_detail() /
# list_datasets(); this module only renders and relays.

#' Variable search module UI
#' @param id module id
#' @param multiple if `TRUE`, adds the multi-select controls: an "add to
#'   basket" button under the results and a persistent selection-basket card
#'   (milestone 11) - pair with `mod_variable_search_server(selection = "multiple")`
#' @return a tagList
#' @export
mod_variable_search_ui <- function(id, multiple = FALSE) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4, textInput(ns("query"), "Search the ingested catalog",
                          placeholder = "name, phv, description, dataset, coded-value label")),
      column(4, selectInput(ns("dataset"), "Dataset filter", choices = c("All datasets" = ""))),
      column(4, selectInput(ns("type"), "Type filter", choices = c("All types" = "")))
    ),
    uiOutput(ns("truncated_note")),
    DT::DTOutput(ns("results")),
    if (multiple) div(
      style = "margin-top: 8px;",
      actionButton(ns("basket_add"), "Add selected to basket", class = "btn-outline-primary btn-sm")
    ),
    if (multiple) bslib::card(
      bslib::card_header("Selection basket (kept across searches)"),
      DT::DTOutput(ns("basket")),
      div(
        actionButton(ns("basket_remove"), "Remove selected", class = "btn-sm"),
        actionButton(ns("basket_clear"), "Clear basket", class = "btn-sm"),
        actionButton(ns("use_basket"), "Use basket as sources", class = "btn-primary btn-sm")
      )
    ),
    uiOutput(ns("detail"))
  )
}

#' Variable search module server
#'
#' @param id module id
#' @param state an [app_state()] list (uses `catalog_rev` and `active_study`)
#' @param selection `"single"` (default) or `"multiple"`; with `"multiple"`
#'   the results table multi-selects and a persistent basket accumulates
#'   picks across searches (milestone 11)
#' @return a list of reactives: `use_as_source` and `seed_target` (each a
#'   `list(detail, at)` event payload, `NULL` until first fired),
#'   `selected_detail` (the currently shown [get_variable_detail()] result),
#'   `basket` (data.frame of basket rows), and `use_many_as_sources`
#'   (a `list(details, at)` event carrying one [get_variable_detail()]
#'   result per basket row)
#' @export
mod_variable_search_server <- function(id, state, selection = c("single", "multiple")) {
  selection <- match.arg(selection)
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    use_as_source <- reactiveVal(NULL)
    seed_target <- reactiveVal(NULL)
    use_many_as_sources <- reactiveVal(NULL)
    empty_basket <- data.frame(
      var_name = character(0), phv_id = character(0), dataset_name = character(0),
      dataset_accession = character(0), type = character(0), description = character(0),
      stringsAsFactors = FALSE
    )
    basket <- reactiveVal(empty_basket)

    datasets <- reactive({
      state$catalog_rev()
      notify_errors(list_datasets(state$active_study())) %||%
        data.frame(accession = character(0), name = character(0))
    })

    observeEvent(datasets(), {
      ds <- datasets()
      named <- if (nrow(ds) > 0) {
        stats::setNames(ds$accession, paste0(ds$name, " (", ds$accession, ")"))
      } else {
        character(0)
      }
      updateSelectInput(session, "dataset", choices = c("All datasets" = "", named),
                        selected = input$dataset %||% "")
    })

    observe({
      state$catalog_rev()
      types <- notify_errors(list_variable_types(state$active_study())) %||% character(0)
      updateSelectInput(session, "type", choices = c("All types" = "", types),
                        selected = isolate(input$type) %||% "")
    })

    results <- reactive({
      state$catalog_rev()
      notify_errors(search_variables(
        query = input$query,
        study_accession = state$active_study(),
        dataset_accession = if (nzchar(input$dataset %||% "")) input$dataset else NULL,
        type_filter = if (nzchar(input$type %||% "")) input$type else NULL
      )) %||% data.frame()
    })

    output$truncated_note <- renderUI({
      res <- results()
      if (isTRUE(attr(res, "truncated"))) {
        div(class = "alert alert-warning py-1 px-2",
            sprintf("Showing the first %d of %d matching variables. Narrow the search or use the dataset/type filters to see the rest.",
                    attr(res, "limit"), attr(res, "total")))
      }
    })

    output$results <- DT::renderDT({
      res <- results()
      if (nrow(res) == 0) {
        return(DT::datatable(data.frame(message = "No matches (has a study been ingested?)"),
                             rownames = FALSE, selection = "none", options = list(dom = "t")))
      }
      show <- res[, c("var_name", "phv_id", "dataset_name", "dataset_accession", "type", "units", "n", "description")]
      DT::datatable(show, rownames = FALSE, selection = selection,
                    options = list(pageLength = 10, dom = "ltip", scrollX = TRUE))
    })

    # ---- selection basket (selection = "multiple", milestone 11) ---------------
    observeEvent(input$basket_add, {
      sel <- input$results_rows_selected
      res <- results()
      req(length(sel) > 0, nrow(res) > 0)
      picked <- res[sel, c("var_name", "phv_id", "dataset_name", "dataset_accession", "type", "description"), drop = FALSE]
      merged <- rbind(basket(), picked)
      basket(merged[!duplicated(merged$phv_id), , drop = FALSE])
    })

    observeEvent(input$basket_remove, {
      sel <- input$basket_rows_selected
      req(length(sel) > 0)
      basket(basket()[-sel, , drop = FALSE])
    })

    observeEvent(input$basket_clear, basket(empty_basket))

    output$basket <- DT::renderDT({
      b <- basket()
      if (nrow(b) == 0) {
        return(DT::datatable(data.frame(message = "Basket empty - select result rows and add them."),
                             rownames = FALSE, selection = "none", options = list(dom = "t")))
      }
      DT::datatable(b, rownames = FALSE, selection = "multiple",
                    options = list(pageLength = 5, dom = "tip", scrollX = TRUE))
    })

    observeEvent(input$use_basket, {
      b <- basket()
      req(nrow(b) > 0)
      details <- lapply(b$phv_id, function(phv) notify_errors(get_variable_detail(phv)))
      details <- Filter(Negate(is.null), details)
      req(length(details) > 0)
      use_many_as_sources(list(details = details, at = input$use_basket))
    })

    selected_detail <- reactive({
      sel <- input$results_rows_selected
      res <- results()
      if (is.null(sel) || length(sel) == 0 || nrow(res) == 0) return(NULL)
      notify_errors(get_variable_detail(res$phv_id[sel[1]]))
    })

    output$detail <- renderUI({
      detail <- selected_detail()
      if (is.null(detail)) return(NULL)
      v <- detail$variable
      accession_text <- paste0(v$phv_id, " / ", v$dataset_accession)

      stats_row <- function(label, value) {
        if (is.null(value) || is.na(value)) return(NULL)
        tags$tr(tags$th(label), tags$td(as.character(value)))
      }

      enum_table <- NULL
      if (nrow(detail$enums) > 0) {
        enum_table <- tags$table(
          class = "table table-sm table-striped w-auto",
          tags$thead(tags$tr(tags$th("Code"), tags$th("Label"), tags$th("Count"))),
          tags$tbody(lapply(seq_len(nrow(detail$enums)), function(i) {
            tags$tr(tags$td(detail$enums$code[i]), tags$td(detail$enums$label[i]),
                    tags$td(format(detail$enums$count[i], big.mark = ",")))
          }))
        )
      } else if (nrow(detail$dict_values) > 0) {
        enum_table <- tags$table(
          class = "table table-sm table-striped w-auto",
          tags$thead(tags$tr(tags$th("Code"), tags$th("Label (data_dict)"))),
          tags$tbody(lapply(seq_len(nrow(detail$dict_values)), function(i) {
            tags$tr(tags$td(detail$dict_values$code[i]), tags$td(detail$dict_values$label[i]))
          }))
        )
      }

      examples <- NULL
      if (nrow(detail$examples) > 0) {
        examples <- p(tags$b("Example values: "),
                      paste(utils::head(detail$examples$value, 8), collapse = ", "))
      }

      bslib::card(
        bslib::card_header(
          span(tags$b(v$var_name), " - ", tags$code(accession_text), " ",
               tags$button(
                 class = "btn btn-outline-secondary btn-sm", type = "button",
                 onclick = sprintf("navigator.clipboard.writeText('%s')", v$phv_id),
                 "Copy accession"
               ))
        ),
        p(v$description),
        tags$table(
          class = "table table-sm w-auto",
          tags$tbody(
            stats_row("Dataset", paste0(v$dataset_name, " (", v$dataset_accession, ")")),
            stats_row("Type", v$type),
            stats_row("Reported type", v$reported_type),
            stats_row("Units", v$units),
            stats_row("n", v$n),
            stats_row("nulls", v$nulls),
            stats_row("Mean", v$mean), stats_row("SD", v$sd), stats_row("Median", v$median),
            stats_row("Min", v$min), stats_row("Max", v$max),
            stats_row("Male / Female",
                      if (!is.na(v$male_count) || !is.na(v$female_count)) {
                        paste0(v$male_count, " / ", v$female_count)
                      } else NA)
          )
        ),
        enum_table,
        examples,
        div(
          actionButton(ns("use_as_source"), "Use as source for selected target variable",
                       class = "btn-primary btn-sm"),
          actionButton(ns("seed_target"), "Seed a new target variable from this",
                       class = "btn-success btn-sm")
        )
      )
    })

    observeEvent(input$use_as_source, {
      detail <- selected_detail()
      req(detail)
      use_as_source(list(detail = detail, at = input$use_as_source))
    })

    observeEvent(input$seed_target, {
      detail <- selected_detail()
      req(detail)
      seed_target(list(detail = detail, at = input$seed_target))
    })

    list(
      use_as_source = use_as_source,
      seed_target = seed_target,
      selected_detail = selected_detail,
      basket = basket,
      use_many_as_sources = use_many_as_sources
    )
  })
}
