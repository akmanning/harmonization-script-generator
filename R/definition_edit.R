#' Create a new, empty harmonization definition
#'
#' The Target editor's "new definition" starting point: a valid-shaped
#' skeleton with no variables yet (it fails [validate_definition()] until at
#' least one variable is added, which the editor surfaces live).
#'
#' @param name harmonization name (e.g. `"TOPMed_Lipids"`)
#' @param version version string (e.g. `"0.1"`)
#' @param contacts optional character vector of contact emails
#' @return a harmonization definition list (SPEC section 2.3)
#' @export
definition_new <- function(name, version, contacts = NULL) {
  list(
    harmonization = compact(list(
      name = name,
      version = as.character(version),
      date = format(Sys.Date()),
      contacts = if (length(contacts) > 0) as.list(contacts) else NULL,
      visit_placeholder = "_EX",
      missing_codes = list(categorical = "-9", continuous = NA)
    )),
    variables = list()
  )
}

#' Create a new, empty category-level harmonization definition
#'
#' The Target editor's "new definition" flow with the category kind chosen
#' (milestone 9): like [definition_new()] but carrying
#' `harmonization.category_name` instead of `name` (D8), and never an
#' `output_file_pattern` (study-level only, D11).
#'
#' @param category_name the category's identity (e.g. `"Lipid_variables"`)
#' @param version version string (plain, e.g. `"1"`)
#' @param label optional human-readable display name (e.g. `"Lipids"`)
#' @param contacts optional character vector of contact emails
#' @return a category-level harmonization definition list
#' @export
definition_new_category <- function(category_name, version, label = NULL, contacts = NULL) {
  list(
    harmonization = compact(list(
      category_name = category_name,
      version = as.character(version),
      date = format(Sys.Date()),
      contacts = if (length(contacts) > 0) as.list(contacts) else NULL,
      label = label,
      visit_placeholder = "_EX",
      missing_codes = list(categorical = "-9", continuous = NA)
    )),
    variables = list()
  )
}

#' Kind-aware download filename for a definition (D12)
#'
#' Category definitions download as `variable_category_{category_name}.{ext}`
#' (the D9 library convention); study definitions keep `{name}_v{version}.{ext}`.
#'
#' @param def a harmonization definition list
#' @param ext file extension without the dot (default `"yaml"`)
#' @return the file name string
#' @export
definition_filename <- function(def, ext = "yaml") {
  if (definition_kind(def) == "category") {
    sprintf("variable_category_%s.%s", def$harmonization$category_name, ext)
  } else {
    sprintf("%s_v%s.%s", def$harmonization$name, def$harmonization$version, ext)
  }
}

#' Add or replace one variable in a harmonization definition
#'
#' @param def a harmonization definition list
#' @param variable a definition variable list (must at minimum carry `name`
#'   and `type`)
#' @param index position to replace (1-based); `NULL` (default) appends
#' @return the updated definition
#' @export
definition_upsert_variable <- function(def, variable, index = NULL) {
  if (is_blank(variable$name)) stop("variable needs a non-blank 'name'", call. = FALSE)
  if (is_blank(variable$type)) stop("variable needs a non-blank 'type'", call. = FALSE)
  existing <- vapply(def$variables, function(v) v$name, character(1))
  if (is.null(index)) {
    if (variable$name %in% existing) {
      stop("definition already has a variable named '", variable$name, "'", call. = FALSE)
    }
    def$variables[[length(def$variables) + 1]] <- variable
  } else {
    if (index < 1 || index > length(def$variables)) {
      stop("no definition variable at index ", index, call. = FALSE)
    }
    if (variable$name %in% existing[-index]) {
      stop("definition already has a variable named '", variable$name, "'", call. = FALSE)
    }
    def$variables[[index]] <- variable
  }
  def
}

#' Remove one variable from a harmonization definition
#' @param def a harmonization definition list
#' @param index 1-based position to remove
#' @return the updated definition
#' @export
definition_remove_variable <- function(def, index) {
  if (index < 1 || index > length(def$variables)) {
    stop("no definition variable at index ", index, call. = FALSE)
  }
  def$variables[[index]] <- NULL
  def
}

#' Move one variable up or down in a harmonization definition
#'
#' Variable order is the output column order (SPEC section 2.3), so the
#' Target editor exposes reordering directly.
#'
#' @param def a harmonization definition list
#' @param index 1-based position of the variable to move
#' @param offset positions to move by (`-1` = up one, `1` = down one); moves
#'   that would leave the list are clamped to the ends
#' @return the updated definition
#' @export
definition_move_variable <- function(def, index, offset) {
  n <- length(def$variables)
  if (index < 1 || index > n) stop("no definition variable at index ", index, call. = FALSE)
  target <- max(1, min(n, index + offset))
  if (target == index) return(def)
  v <- def$variables[[index]]
  def$variables[[index]] <- NULL
  def$variables <- append(def$variables, list(v), after = target - 1)
  def
}

#' Parse user-entered coding text into a definition coding map
#'
#' The Target editor's coding field accepts one `code = label` pair per line
#' (or `;`-separated, the CSV cell convention). Delegates to
#' [parse_coding_cell()]; free text that isn't cleanly `code = label` pairs
#' is kept as a string (the definition format's polymorphic coding).
#'
#' @param text the raw textarea contents (may be `NULL`/blank)
#' @return `NULL`, a named list, or a character scalar
#' @export
coding_text_to_list <- function(text) {
  if (is.null(text) || is.na(text) || !nzchar(trimws(text))) return(NULL)
  parse_coding_cell(gsub("\r?\n", "; ", trimws(text)))
}

#' Format a definition coding map back into editable text
#' @param coding `NULL`, a named list, or a character scalar
#' @return a string with one `code = label` pair per line (or the raw string)
#' @export
coding_list_to_text <- function(coding) {
  if (is.null(coding)) return("")
  if (is.character(coding) && is.null(names(coding))) return(paste(coding, collapse = "\n"))
  paste(sprintf("%s = %s", names(coding), unlist(coding, use.names = FALSE)), collapse = "\n")
}

#' Seed a new definition variable from a catalog variable detail
#'
#' The detail panel's "seed a new target variable from this" action
#' (SPEC section 3, Target editor): pre-fills name, type, units, description,
#' and - for coded variables - the coding table from the var_report enum
#' labels.
#'
#' @param detail a [get_variable_detail()] result
#' @return a definition variable list, ready for [definition_upsert_variable()]
#' @export
seed_variable_from_detail <- function(detail) {
  v <- detail$variable
  enums <- detail$enums
  has_enums <- !is.null(enums) && nrow(enums) > 0

  type <- tolower(v$type %||% NA_character_)
  type <- if (!is.na(type) && type %in% DEFINITION_VARIABLE_TYPES) {
    type
  } else if (has_enums) {
    "categorical"
  } else if (!is.na(type) && grepl("integer|decimal|num", type)) {
    "continuous"
  } else {
    "string"
  }

  coding <- NULL
  if (has_enums) {
    codes <- as.character(enums$code)
    labels <- as.character(enums$label)
    labels[is.na(labels) | !nzchar(labels)] <- codes[is.na(labels) | !nzchar(labels)]
    coding <- stats::setNames(as.list(labels), codes)
  }

  compact(list(
    name = v$var_name,
    exam_specific = FALSE,
    type = type,
    units = if (!is.na(v$units %||% NA_character_) && nzchar(v$units)) v$units else NULL,
    description = if (!is.na(v$description %||% NA_character_) && nzchar(v$description)) v$description else NULL,
    coding = coding
  ))
}

#' Build the multi-source derivation rows for one derived target
#'
#' The Gap Filler's basket-to-target action with several sources selected
#' (milestone 11): mirrors the multi-source convention of the ARIC reference
#' CSVs - one `derived` row carrying the final-variable metadata
#' (`needs_derived = "Y"`, blank source columns), plus one `helper` row per
#' source variable (full catalog metadata, blank final fields) whose note
#' names its `<VARNAME>_derive_<target>` extraction column so the extraction
#' plan can resolve it.
#'
#' @param details a list of [get_variable_detail()] results (the sources)
#' @param final_variable_name the derived target's (exam-expanded) name
#' @param final_data_type the target's type
#' @param cohort_label optional cohort label to pre-fill
#' @param note free-text note for the `derived` row; defaults to naming the
#'   source variables
#' @param category optional mapping category (D14)
#' @return a data.frame with exactly [MAPPING_CSV_COLUMNS]:
#'   the `derived` row first, then one `helper` row per source
#' @export
derived_mapping_rows <- function(details, final_variable_name, final_data_type,
                                 cohort_label = NA_character_, note = NA_character_,
                                 category = NA_character_) {
  stopifnot(length(details) >= 1)
  source_names <- vapply(details, function(d) d$variable$var_name, character(1))
  if (is.na(note) || !nzchar(trimws(note))) {
    note <- sprintf("Derived from %s", paste(source_names, collapse = ", "))
  }

  derived <- data.frame(
    accession = details[[1]]$variable$study_accession %||% NA_character_,
    cohort_label = cohort_label,
    dataset_accession = NA_character_, dataset_name = NA_character_,
    dataset_description = NA_character_, variable_accession = NA_character_,
    variable_name = NA_character_, variable_description = NA_character_,
    useTF = "TRUE", needs_derived = "Y",
    final_variable_name = final_variable_name, final_data_type = final_data_type,
    source_type = "derived", note = note, category = category,
    stringsAsFactors = FALSE
  )[, MAPPING_CSV_COLUMNS]

  helpers <- lapply(details, function(d) {
    v <- d$variable
    data.frame(
      accession = v$study_accession %||% NA_character_,
      cohort_label = cohort_label,
      dataset_accession = v$dataset_accession,
      dataset_name = v$dataset_name %||% NA_character_,
      dataset_description = v$dataset_description %||% NA_character_,
      variable_accession = v$phv_id,
      variable_name = v$var_name,
      variable_description = v$description %||% NA_character_,
      useTF = "TRUE", needs_derived = "Y",
      final_variable_name = NA_character_, final_data_type = NA_character_,
      source_type = "helper",
      note = sprintf("Input to derived %s; extracted as %s_derive_%s",
                     final_variable_name, v$var_name, final_variable_name),
      category = category,
      stringsAsFactors = FALSE
    )[, MAPPING_CSV_COLUMNS]
  })

  do.call(rbind, c(list(derived), helpers))
}

#' Build a mapping CSV row from a catalog variable detail
#'
#' The detail panel's "use as source for selected target variable" action:
#' pre-fills a full mapping row (all [MAPPING_CSV_COLUMNS]) with the source
#' variable's accessions and descriptions from the catalog, aimed at the
#' given target variable.
#'
#' @param detail a [get_variable_detail()] result
#' @param final_variable_name the target (exam-expanded) variable name
#' @param final_data_type the target variable's type
#' @param cohort_label optional cohort label to pre-fill
#' @param source_type mapping `source_type`, default `"dbgap_variable"`
#' @param note optional free-text note
#' @param category optional mapping category (D14)
#' @return a one-row data.frame with exactly [MAPPING_CSV_COLUMNS]
#' @export
mapping_row_from_detail <- function(detail, final_variable_name, final_data_type,
                                    cohort_label = NA_character_,
                                    source_type = "dbgap_variable", note = NA_character_,
                                    category = NA_character_) {
  v <- detail$variable
  data.frame(
    accession = v$study_accession %||% NA_character_,
    cohort_label = cohort_label,
    dataset_accession = v$dataset_accession,
    dataset_name = v$dataset_name %||% NA_character_,
    dataset_description = v$dataset_description %||% NA_character_,
    variable_accession = v$phv_id,
    variable_name = v$var_name,
    variable_description = v$description %||% NA_character_,
    useTF = "TRUE",
    needs_derived = "N",
    final_variable_name = final_variable_name,
    final_data_type = final_data_type,
    source_type = source_type,
    note = note,
    category = category,
    stringsAsFactors = FALSE
  )[, MAPPING_CSV_COLUMNS]
}
