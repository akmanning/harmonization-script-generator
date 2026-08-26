# Project setup tab (SPEC section 3.2): the section-2.4 configuration form,
# config save/load, and selection of the active study + harmonization
# definition. Assembly/validation delegates to assemble_project_config() /
# read/write_project_config(); definition IO to read_definition() /
# import_definition_csv().

#' Project setup module UI
#' @param id module id
#' @return a tagList
#' @export
mod_project_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        6,
        bslib::card(
          bslib::card_header("Project"),
          fluidRow(
            column(4, textInput(ns("cohort_label"), "Cohort label", placeholder = "ARIC")),
            column(4, textInput(ns("phase_label"), "Phase label", value = "N/A")),
            column(4, textInput(ns("study_accession"), "Study accession", placeholder = "phs000280.v9.p3"))
          ),
          fluidRow(
            column(4, textInput(ns("analyst"), "Analyst initials")),
            column(4, textInput(ns("date_string"), "Date string", placeholder = "AUG2026"))
          ),
          textAreaInput(ns("consent_groups"), "Consent groups (one 'suffix = tag' per line)",
                        value = "", rows = 3, placeholder = "c1 = HMB-IRB\nc2 = DS-CVD-IRB"),
          textInput(ns("dbgap_root"), "dbGaP file root (bucket or local dir)", width = "100%"),
          textInput(ns("output_root"), "Output root (raw_data/ + transformed_data/)", width = "100%"),
          fluidRow(
            column(6, textInput(ns("raw_data_subdir"), "Raw data subdir", value = "raw_data")),
            column(6, textInput(ns("transformed_data_subdir"), "Transformed data subdir", value = "transformed_data"))
          ),
          textInput(ns("dbgap_file_template"), "dbGaP file path template",
                    value = DEFAULT_DBGAP_FILE_TEMPLATE, width = "100%"),
          radioButtons(ns("attendance_mode"), "Attendance handling (decision D1)",
                       choices = c("Keep all participants, flag attendance (harmonization doc)" = "keep_all",
                                   "Filter to attendees (legacy notebook behavior)" = "filter"),
                       selected = "keep_all"),
          textInput(ns("attendance_variable"), "Attendance flag variable", value = "Attended_exam_EX"),
          actionButton(ns("apply"), "Apply configuration", class = "btn-primary"),
          uiOutput(ns("config_status"))
        )
      ),
      column(
        6,
        bslib::card(
          bslib::card_header("Subject-ID linkage (optional)"),
          fluidRow(
            column(6, textInput(ns("linkage_dataset_accession"), "Dataset accession", placeholder = "pht001440.v7.p3")),
            column(6, textInput(ns("linkage_dataset_name"), "Dataset name", placeholder = "ARIC_Subject"))
          ),
          textInput(ns("linkage_file_template"), "Subject-ID linkage file name template",
                    value = DEFAULT_LINKAGE_FILE_TEMPLATE, width = "100%"),
          fluidRow(
            column(6, textInput(ns("linkage_subject_id_column"), "Subject-ID column", value = "SUBJECT_ID")),
            column(6, textInput(ns("linkage_dbgap_id_column"), "dbGaP-ID column", value = "dbGaP_Subject_ID"))
          )
        ),
        bslib::card(
          bslib::card_header("Save / load configuration"),
          fileInput(ns("config_file"), "Load config YAML", accept = c(".yaml", ".yml")),
          downloadButton(ns("config_download"), "Download config YAML", class = "btn-sm")
        ),
        bslib::card(
          bslib::card_header("Active harmonization definition"),
          selectInput(ns("bundled_definition"), "Bundled definitions",
                      choices = c("(choose)" = "")),
          actionButton(ns("load_bundled"), "Load bundled definition", class = "btn-outline-primary btn-sm"),
          fileInput(ns("definition_file"), "Or load a definition file (.yaml or CSV import)",
                    accept = c(".yaml", ".yml", ".csv")),
          uiOutput(ns("definition_status")),
          uiOutput(ns("study_status"))
        )
      )
    )
  )
}

#' Project setup module server
#' @param id module id
#' @param state an [app_state()] list
#' @return a list of reactives for tests: `config` (the active config)
#' @export
mod_project_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    config_errors <- reactiveVal(character(0))

    # ---- form -> config -------------------------------------------------------
    observeEvent(input$apply, {
      result <- tryCatch({
        linkage <- list(
          dataset_accession = input$linkage_dataset_accession,
          dataset_name = input$linkage_dataset_name,
          file_template = input$linkage_file_template,
          subject_id_column = input$linkage_subject_id_column,
          dbgap_id_column = input$linkage_dbgap_id_column
        )
        assemble_project_config(
          project = list(
            cohort_label = input$cohort_label, phase_label = input$phase_label,
            study_accession = input$study_accession,
            analyst = input$analyst, date_string = input$date_string
          ),
          consent_groups = parse_consent_groups_text(input$consent_groups),
          paths = list(
            dbgap_root = input$dbgap_root, output_root = input$output_root,
            raw_data_subdir = input$raw_data_subdir,
            transformed_data_subdir = input$transformed_data_subdir,
            dbgap_file_template = input$dbgap_file_template
          ),
          linkage = linkage,
          attendance = list(mode = input$attendance_mode, variable = input$attendance_variable)
        )
      }, error = function(e) e)
      if (inherits(result, "error")) {
        config_errors(strsplit(conditionMessage(result), "\n")[[1]])
      } else {
        config_errors(character(0))
        state$config(result)
        showNotification("Configuration applied.", type = "message")
      }
    })

    output$config_status <- renderUI({
      errors <- config_errors()
      if (length(errors) > 0) {
        return(div(class = "alert alert-danger", tags$ul(lapply(errors, tags$li))))
      }
      if (!is.null(state$config())) {
        div(class = "alert alert-success", "Configuration valid and active.")
      }
    })

    # ---- config load/save -----------------------------------------------------
    fill_form_from_config <- function(config) {
      p <- config$project
      updateTextInput(session, "cohort_label", value = p$cohort_label %||% "")
      updateTextInput(session, "phase_label", value = p$phase_label %||% "")
      updateTextInput(session, "study_accession", value = p$study_accession %||% "")
      updateTextInput(session, "analyst", value = p$analyst %||% "")
      updateTextInput(session, "date_string", value = p$date_string %||% "")
      updateTextAreaInput(session, "consent_groups",
                          value = format_consent_groups_text(config$consent_groups))
      updateTextInput(session, "dbgap_root", value = config$paths$dbgap_root %||% "")
      updateTextInput(session, "output_root", value = config$paths$output_root %||% "")
      updateTextInput(session, "raw_data_subdir", value = config$paths$raw_data_subdir %||% "raw_data")
      updateTextInput(session, "transformed_data_subdir",
                      value = config$paths$transformed_data_subdir %||% "transformed_data")
      updateTextInput(session, "dbgap_file_template",
                      value = config$paths$dbgap_file_template %||% DEFAULT_DBGAP_FILE_TEMPLATE)
      lk <- config$linkage
      updateTextInput(session, "linkage_dataset_accession", value = lk$dataset_accession %||% "")
      updateTextInput(session, "linkage_dataset_name", value = lk$dataset_name %||% "")
      updateTextInput(session, "linkage_file_template",
                      value = lk$file_template %||% DEFAULT_LINKAGE_FILE_TEMPLATE)
      updateTextInput(session, "linkage_subject_id_column", value = lk$subject_id_column %||% "SUBJECT_ID")
      updateTextInput(session, "linkage_dbgap_id_column", value = lk$dbgap_id_column %||% "dbGaP_Subject_ID")
      updateRadioButtons(session, "attendance_mode", selected = config$attendance$mode %||% "keep_all")
      updateTextInput(session, "attendance_variable",
                      value = config$attendance$variable %||% "Attended_exam_EX")
    }

    observeEvent(input$config_file, {
      config <- notify_errors(read_project_config(input$config_file$datapath))
      if (is.null(config)) return()
      state$config(config)
      state$config_path(input$config_file$name)
      config_errors(character(0))
      fill_form_from_config(config)
      showNotification(paste("Loaded configuration:", input$config_file$name), type = "message")
    })

    output$config_download <- downloadHandler(
      filename = function() "config.yaml",
      content = function(file) {
        req(state$config())
        write_project_config(state$config(), file)
      }
    )

    # ---- definition selection ---------------------------------------------------
    bundled <- reactive({
      dir <- system.file("harmonizations", package = "hsgen")
      files <- list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE)
      stats::setNames(files, basename(files))
    })
    observeEvent(bundled(), {
      updateSelectInput(session, "bundled_definition",
                        choices = c("(choose)" = "", bundled()))
    })
    observeEvent(input$load_bundled, {
      req(nzchar(input$bundled_definition %||% ""))
      def <- notify_errors(read_definition(input$bundled_definition))
      if (is.null(def)) return()
      state$definition(def)
      state$definition_path(input$bundled_definition)
      state_revalidate_mappings(state)
      showNotification(paste("Loaded definition:", basename(input$bundled_definition)), type = "message")
    })
    observeEvent(input$definition_file, {
      path <- input$definition_file$datapath
      def <- notify_errors({
        if (grepl("\\.csv$", input$definition_file$name, ignore.case = TRUE)) {
          import_definition_csv(path, name = tools::file_path_sans_ext(input$definition_file$name),
                                version = "imported")
        } else {
          read_definition(path)
        }
      })
      if (is.null(def)) return()
      state$definition(def)
      state$definition_path(input$definition_file$name)
      state_revalidate_mappings(state)
      showNotification(paste("Loaded definition:", input$definition_file$name), type = "message")
    })

    output$definition_status <- renderUI({
      def <- state$definition()
      if (is.null(def)) return(gate_message("No harmonization definition loaded yet."))
      div(class = "alert alert-success",
          sprintf("Active definition: %s v%s (%d variables)",
                  def$harmonization$name, def$harmonization$version, length(def$variables)))
    })
    output$study_status <- renderUI({
      study <- state$active_study()
      if (is.null(study)) return(gate_message("No study ingested/selected yet (tab 1)."))
      div(class = "alert alert-success", paste("Active study:", study))
    })

    list(config = state$config)
  })
}
