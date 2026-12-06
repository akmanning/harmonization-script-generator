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
          bslib::card_header("Trait data source (decision D16)"),
          radioButtons(ns("trait_method"), "How the extraction script obtains the trait data",
                       choices = c("dbGaP phenotype files (consent-group files; settings at left)" = "dbgap_files",
                                   "PIC-SURE API (picsure R adapter)" = "picsure"),
                       selected = "dbgap_files"),
          conditionalPanel(
            sprintf("input['%s'] == 'picsure'", ns("trait_method")),
            selectizeInput(ns("picsure_platform"), "PIC-SURE platform (member name, or a full https:// URL)",
                           choices = PICSURE_KNOWN_PLATFORMS, selected = "BDC_AUTHORIZED",
                           options = list(create = TRUE)),
            fluidRow(
              column(6, textInput(ns("picsure_token_env"), "Token environment variable",
                                  value = DEFAULT_PICSURE_TOKEN_ENV)),
              column(6, textInput(ns("picsure_token_file"), "Token file (optional fallback)"))
            ),
            helpText("The token itself is never stored: the generated script reads it from this ",
                     "environment variable (or the first line of the file) at run time."),
            textInput(ns("picsure_concept_path_template"), "Concept-path template",
                      value = DEFAULT_PICSURE_CONCEPT_TEMPLATE, width = "100%"),
            helpText("Placeholders: {phs} {pht_base} {phv_base} {VARNAME} {DATASET}."),
            textInput(ns("picsure_subject_id_concept"), "Subject_ID concept path (optional)", width = "100%"),
            textInput(ns("picsure_dbgap_subject_id_concept"), "dbGaP_Subject_ID concept path (optional)", width = "100%"),
            helpText("Without a Subject_ID concept, Subject_ID is PIC-SURE's own participant id, ",
                     "not the dbGaP SUBJECT_ID. The dbGaP linkage file is not read in PIC-SURE mode.")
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
                      choices = character(0), multiple = TRUE),
          helpText("Select one file to load it directly (study or category). Select several ",
                   "category definitions to compose them into a study definition - the core ",
                   "dbGAP_variables category is always included in a composition (D15)."),
          fluidRow(
            column(7, textInput(ns("composed_name"), "Composed study name", value = "Composed_Study")),
            column(5, textInput(ns("composed_version"), "Version", value = "0.1"))
          ),
          actionButton(ns("load_bundled"), "Load bundled definition(s)", class = "btn-outline-primary btn-sm"),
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
          attendance = list(mode = input$attendance_mode, variable = input$attendance_variable),
          trait_source = list(method = input$trait_method %||% "dbgap_files"),
          picsure = list(
            platform = input$picsure_platform,
            token_env = input$picsure_token_env,
            token_file = input$picsure_token_file,
            concept_path_template = input$picsure_concept_path_template,
            subject_id_concept = input$picsure_subject_id_concept,
            dbgap_subject_id_concept = input$picsure_dbgap_subject_id_concept
          )
        )
      }, error = function(e) e)
      if (inherits(result, "error")) {
        config_errors(strsplit(conditionMessage(result), "\n")[[1]])
      } else {
        config_errors(character(0))
        state$config(result)
        # core mapping rows derive from the configuration (D15), so composed
        # mappings must be rebuilt when it changes
        state_revalidate_mappings(state)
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
      ps <- config$picsure
      updateRadioButtons(session, "trait_method", selected = trait_source_method(config))
      updateSelectizeInput(session, "picsure_platform",
                           choices = union(PICSURE_KNOWN_PLATFORMS, ps$platform),
                           selected = ps$platform %||% "BDC_AUTHORIZED")
      updateTextInput(session, "picsure_token_env", value = ps$token_env %||% DEFAULT_PICSURE_TOKEN_ENV)
      updateTextInput(session, "picsure_token_file", value = ps$token_file %||% "")
      updateTextInput(session, "picsure_concept_path_template",
                      value = ps$concept_path_template %||% DEFAULT_PICSURE_CONCEPT_TEMPLATE)
      updateTextInput(session, "picsure_subject_id_concept", value = ps$subject_id_concept %||% "")
      updateTextInput(session, "picsure_dbgap_subject_id_concept",
                      value = ps$dbgap_subject_id_concept %||% "")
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
    # Both the study-level files in inst/harmonizations/ and the category
    # library in inst/harmonizations/categories/, labeled with kind and
    # label/category_name (milestone 9).
    bundled <- reactive({
      base <- system.file("harmonizations", package = "hsgen")
      study_files <- list.files(base, pattern = "\\.ya?ml$", full.names = TRUE)
      category_files <- list.files(file.path(base, "categories"),
                                   pattern = "\\.ya?ml$", full.names = TRUE)
      label_for <- function(path) {
        def <- tryCatch(read_definition(path, validate = FALSE), error = function(e) NULL)
        h <- def$harmonization
        if (!is.null(h$category_name)) {
          sprintf("category: %s v%s (%s)", h$category_name, h$version %||% "?", h$label %||% h$category_name)
        } else {
          sprintf("study: %s v%s", h$name %||% basename(path), h$version %||% "?")
        }
      }
      list(
        `Study definitions` = stats::setNames(study_files, vapply(study_files, label_for, character(1))),
        `Category definitions` = stats::setNames(category_files, vapply(category_files, label_for, character(1)))
      )
    })
    observeEvent(bundled(), {
      # the core category is pre-selected: it is always part of a composed
      # study definition (D15; compose_definitions() re-adds it if deselected)
      core <- grep(sprintf("variable_category_%s\\.ya?ml$", CORE_CATEGORY_NAME),
                   unlist(bundled(), use.names = FALSE), value = TRUE)
      updateSelectInput(session, "bundled_definition", choices = bundled(), selected = core)
    })

    load_definition <- function(def, path, sources, label) {
      state$definition(def)
      state$definition_path(path)
      state$definition_sources(sources)
      state_revalidate_mappings(state)
      showNotification(paste("Loaded definition:", label), type = "message")
    }

    observeEvent(input$load_bundled, {
      paths <- input$bundled_definition
      paths <- paths[nzchar(paths %||% character(0))]
      req(length(paths) > 0)
      if (length(paths) == 1) {
        def <- notify_errors(read_definition(paths))
        if (is.null(def)) return()
        sources <- if (definition_kind(def) == "category") {
          list(list(file = basename(paths),
                    category_name = def$harmonization$category_name,
                    version = def$harmonization$version))
        } else NULL
        load_definition(def, paths, sources, basename(paths))
      } else {
        name <- trimws(input$composed_name %||% "")
        if (!nzchar(name)) name <- "Composed_Study"
        version <- trimws(input$composed_version %||% "")
        if (!nzchar(version)) version <- "0.1"
        def <- notify_errors(compose_definitions(as.list(paths), name = name, version = version))
        if (is.null(def)) return()
        load_definition(def, NULL, def$harmonization$sources,
                        sprintf("%s (composed from %d categories)", name,
                                length(def$harmonization$sources)))
      }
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
      sources <- if (definition_kind(def) == "category") {
        list(list(file = input$definition_file$name,
                  category_name = def$harmonization$category_name,
                  version = def$harmonization$version))
      } else def$harmonization$sources
      load_definition(def, input$definition_file$name, sources, input$definition_file$name)
    })

    output$definition_status <- renderUI({
      def <- state$definition()
      if (is.null(def)) return(gate_message("No harmonization definition loaded yet."))
      kind <- definition_kind(def)
      h <- def$harmonization
      identity <- if (kind == "category") h$category_name else h$name
      cats <- if (kind == "study") definition_categories(def) else NULL
      div(class = "alert alert-success",
          sprintf("Active definition: %s v%s (%s%s; %d variables)",
                  identity, h$version, kind,
                  if (length(cats) > 0) paste0("; categories: ", paste(cats, collapse = ", ")) else "",
                  length(def$variables)))
    })
    output$study_status <- renderUI({
      study <- state$active_study()
      if (is.null(study)) return(gate_message("No study ingested/selected yet (tab 1)."))
      div(class = "alert alert-success", paste("Active study:", study))
    })

    list(config = state$config)
  })
}
