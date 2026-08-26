#' `note` substrings that mark a mapping row for analyst attention (SPEC 4.3)
#' @export
NOTE_FLAG_KEYWORDS <- c("CAUTION", "verify", "DO NOT USE")

#' Validate a parsed variable mapping against the catalog and a definition
#'
#' Runs every check in SPEC section 4.3 (plus the parse-level findings from
#' [parse_mapping_csv()]) and returns one combined, structured findings report.
#'
#' @param parsed the list returned by [parse_mapping_csv()]
#' @param definition a harmonization definition list (SPEC section 2.3), e.g.
#'   from [read_definition()]
#' @param con optional open catalog connection; defaults to a fresh [open_catalog_db()]
#' @param study_accession optional study accession to restrict the catalog lookup
#'   to; deliberately *not* taken from the mapping's own `accession` column,
#'   since that column can itself be stale (e.g. a legacy file's
#'   `phs000280.v8.p2` should still be checked against a current `v9.p3`
#'   catalog, not filtered out by it). Defaults to `NULL` (search every
#'   ingested study).
#' @return a list: `findings` (data.frame), `valid` (`TRUE` iff no `"error"`-severity
#'   finding), `exam` (the exam this report is for)
#' @export
validate_mapping <- function(parsed, definition, con = NULL, study_accession = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)

  mapping <- parsed$data
  exam <- parsed$exam
  cols <- parsed$columns_present
  has_source_type <- "source_type" %in% cols

  bases <- extract_base_id(mapping$variable_accession)
  catalog_hits <- catalog_variables_by_base(con, bases, study_accession)

  definition_ok <- !is.na(exam)
  if (!definition_ok) {
    definition_skip_note <- new_finding(
      "definition_checks_skipped", "info", exam = exam,
      message = "exam could not be determined from the filename and none was supplied; skipping definition coverage/orphan checks"
    )
  }

  findings <- bind_findings(
    parsed$findings,
    check_catalog_existence(mapping, bases, catalog_hits, exam),
    check_catalog_identity(mapping, bases, catalog_hits, exam),
    check_catalog_version_current(mapping, bases, catalog_hits, exam),
    if (has_source_type) check_dbgap_variable_final_fields(mapping, exam) else NULL,
    if (has_source_type) check_dataset_merge_key(mapping, exam) else NULL,
    if (has_source_type) check_row_unmapped_variable(mapping, exam) else NULL,
    if (definition_ok) check_definition_orphans(mapping, definition, exam, cols) else definition_skip_note,
    if (definition_ok) check_definition_coverage(mapping, definition, exam, cols) else NULL,
    if (definition_ok) check_category_coverage(mapping, definition, exam, cols) else NULL,
    check_category_known(mapping, definition, exam),
    check_final_name_unique(mapping, exam, cols),
    check_final_name_valid_r(mapping, exam),
    check_note_flags(mapping, exam)
  )

  list(findings = findings, valid = !any(findings$severity == "error"), exam = exam)
}

#' Extract the base accession token (before the first `.`) from a phv/pht id
#' @param x character vector of accession strings, e.g. `"phv00511998.v2.p3"`
#' @return character vector, e.g. `"phv00511998"`; `NA`/blank input gives `NA`
#' @keywords internal
#' @noRd
extract_base_id <- function(x) {
  x <- trimws(x)
  ifelse(is.na(x) | !nzchar(x), NA_character_, sub("\\..*$", "", x))
}

#' Look up catalog variables by their base (unversioned) accession
#'
#' One row per `phv_base` (the catalog holds only the currently-ingested
#' version), so this is a many-to-one lookup: a mapping's stale
#' `variable_accession` and the catalog's current one share the same base.
#'
#' @param con catalog connection
#' @param bases character vector of base ids (as from [extract_base_id()]); `NA` ignored
#' @param study_accession optional study accession to restrict the lookup to
#' @return data.frame with columns `phv_base`, `phv_id`, `var_name`, `dataset_accession`
#' @keywords internal
#' @noRd
catalog_variables_by_base <- function(con, bases, study_accession = NULL) {
  bases <- unique(bases[!is.na(bases)])
  empty <- data.frame(
    phv_base = character(0), phv_id = character(0),
    var_name = character(0), dataset_accession = character(0),
    stringsAsFactors = FALSE
  )
  if (length(bases) == 0) return(empty)

  placeholders <- paste(rep("?", length(bases)), collapse = ",")
  sql <- sprintf(
    "SELECT phv_base, phv_id, var_name, dataset_accession FROM variables WHERE phv_base IN (%s)",
    placeholders
  )
  params <- as.list(bases)
  if (!is.null(study_accession)) {
    sql <- paste0(sql, " AND study_accession = ?")
    params <- c(params, list(study_accession))
  }
  res <- DBI::dbGetQuery(con, sql, params = params)
  res[!duplicated(res$phv_base), , drop = FALSE]
}

#' Expand one definition variable name for a specific exam
#'
#' Non-exam-specific names, and exam-specific names that don't end in the
#' definition's `visit_placeholder`, are returned unchanged. Otherwise the
#' placeholder's literal `X` is replaced by the exam number, e.g. `"FG_EX"`
#' with `visit_placeholder = "_EX"` and `exam = 4` becomes `"FG_E4"`.
#' @keywords internal
#' @noRd
expand_variable_name_for_exam <- function(name, exam_specific, visit_placeholder, exam) {
  if (!isTRUE(exam_specific) || is.na(exam) || !endsWith(name, visit_placeholder)) return(name)
  expanded_suffix <- gsub("X", as.character(exam), visit_placeholder, fixed = TRUE)
  paste0(substr(name, 1, nchar(name) - nchar(visit_placeholder)), expanded_suffix)
}

#' All of a definition's variable names, expanded for one exam
#' @param definition a harmonization definition list
#' @param exam exam number
#' @return character vector, same length/order as `definition$variables`
#' @keywords internal
#' @noRd
definition_names_for_exam <- function(definition, exam) {
  visit_placeholder <- definition$harmonization$visit_placeholder %||% "_EX"
  vapply(definition$variables, function(v) {
    expand_variable_name_for_exam(v$name, isTRUE(v$exam_specific), visit_placeholder, exam)
  }, character(1))
}

# ---- SPEC 4.3 checks -------------------------------------------------------

#' @keywords internal
#' @noRd
check_catalog_existence <- function(mapping, bases, catalog_hits, exam) {
  candidate <- !is.na(mapping$variable_accession) & nzchar(trimws(mapping$variable_accession))
  bad <- which(candidate & !(bases %in% catalog_hits$phv_base))
  if (length(bad) == 0) return(empty_findings())
  new_finding(
    "catalog_variable_missing", "error", exam = exam, row = bad, column = "variable_accession",
    message = sprintf(
      "variable_accession '%s' was not found in the ingested study catalog", mapping$variable_accession[bad]
    )
  )
}

#' @keywords internal
#' @noRd
check_catalog_identity <- function(mapping, bases, catalog_hits, exam) {
  idx <- match(bases, catalog_hits$phv_base)
  candidate <- !is.na(mapping$variable_accession) & nzchar(trimws(mapping$variable_accession)) & !is.na(idx)
  if (!any(candidate)) return(empty_findings())

  cat_varname <- catalog_hits$var_name[idx]
  cat_dataset <- catalog_hits$dataset_accession[idx]
  row_dataset_base <- extract_base_id(mapping$dataset_accession)
  cat_dataset_base <- extract_base_id(cat_dataset)

  varname_mismatch <- candidate & !is.na(cat_varname) &
    toupper(trimws(mapping$variable_name)) != toupper(trimws(cat_varname))
  dataset_mismatch <- candidate & !is.na(cat_dataset_base) & row_dataset_base != cat_dataset_base

  bind_findings(
    if (any(varname_mismatch, na.rm = TRUE)) {
      r <- which(varname_mismatch)
      new_finding(
        "catalog_varname_mismatch", "error", exam = exam, row = r, column = "variable_name",
        message = sprintf(
          "variable_name '%s' does not match catalog var_name '%s' for %s",
          mapping$variable_name[r], cat_varname[r], mapping$variable_accession[r]
        )
      )
    } else NULL,
    if (any(dataset_mismatch, na.rm = TRUE)) {
      r <- which(dataset_mismatch)
      new_finding(
        "catalog_dataset_mismatch", "error", exam = exam, row = r, column = "dataset_accession",
        message = sprintf(
          "dataset_accession '%s' does not match catalog dataset '%s' for %s",
          mapping$dataset_accession[r], cat_dataset[r], mapping$variable_accession[r]
        )
      )
    } else NULL
  )
}

#' @keywords internal
#' @noRd
check_catalog_version_current <- function(mapping, bases, catalog_hits, exam) {
  idx <- match(bases, catalog_hits$phv_base)
  candidate <- !is.na(mapping$variable_accession) & nzchar(trimws(mapping$variable_accession)) & !is.na(idx)
  if (!any(candidate)) return(empty_findings())
  current_phv <- catalog_hits$phv_id[idx]
  stale <- candidate & !is.na(current_phv) & trimws(mapping$variable_accession) != current_phv
  if (!any(stale)) return(empty_findings())
  r <- which(stale)
  new_finding(
    "catalog_stale_version", "warning", exam = exam, row = r, column = "variable_accession",
    message = sprintf(
      "variable_accession '%s' is stale; current catalog version is '%s'",
      mapping$variable_accession[r], current_phv[r]
    )
  )
}

#' @keywords internal
#' @noRd
check_dbgap_variable_final_fields <- function(mapping, exam) {
  is_dbgap <- !is.na(mapping$source_type) & trimws(mapping$source_type) == "dbgap_variable"
  bad <- is_dbgap & (
    is.na(mapping$final_variable_name) | !nzchar(trimws(mapping$final_variable_name)) |
      is.na(mapping$final_data_type) | !nzchar(trimws(mapping$final_data_type))
  )
  if (!any(bad)) return(empty_findings())
  r <- which(bad)
  new_finding(
    "row_missing_final_fields", "error", exam = exam, row = r, column = "final_variable_name",
    message = "source_type is 'dbgap_variable' but final_variable_name and/or final_data_type is blank"
  )
}

#' @keywords internal
#' @noRd
check_dataset_merge_key <- function(mapping, exam) {
  has_dataset <- !is.na(mapping$dataset_accession) & nzchar(trimws(mapping$dataset_accession))
  relevant <- has_dataset & !is.na(mapping$source_type) &
    mapping$source_type %in% c("dbgap_variable", "helper", "merge_key")
  datasets_used <- unique(trimws(mapping$dataset_accession[relevant]))
  if (length(datasets_used) == 0) return(empty_findings())

  # A dataset's join key is established by *any* row that selects its
  # SUBJECT_ID column (SPEC section 4 step 2's literal join-key name),
  # whether labeled `source_type == "merge_key"` (the usual case) or
  # `dbgap_variable` (e.g. the ARIC subject-linkage dataset, whose
  # SUBJECT_ID row also produces the dbGaP_Subject_ID output column and so
  # is never given its own separate merge_key row).
  has_subject_id <- has_dataset & !is.na(mapping$variable_name) &
    toupper(trimws(mapping$variable_name)) == "SUBJECT_ID"
  datasets_with_subject_id <- unique(trimws(mapping$dataset_accession[has_subject_id]))

  missing <- setdiff(datasets_used, datasets_with_subject_id)
  if (length(missing) == 0) return(empty_findings())
  new_finding(
    "dataset_missing_merge_key", "error", exam = exam, column = "dataset_accession",
    message = sprintf("dataset '%s' is used but no row selects its SUBJECT_ID column (needed as the merge key)", missing)
  )
}

#' @keywords internal
#' @noRd
check_row_unmapped_variable <- function(mapping, exam) {
  blank <- is.na(mapping$source_type) | !nzchar(trimws(mapping$source_type))
  if (!any(blank)) return(empty_findings())
  r <- which(blank)
  label <- ifelse(
    !is.na(mapping$final_variable_name[r]) & nzchar(trimws(mapping$final_variable_name[r])),
    mapping$final_variable_name[r], "<blank final_variable_name>"
  )
  new_finding(
    "row_unmapped_variable", "warning", exam = exam, row = r, column = "source_type",
    message = sprintf("row for '%s' has no source_type set yet (not yet mapped)", label)
  )
}

#' @keywords internal
#' @noRd
check_definition_orphans <- function(mapping, definition, exam, cols) {
  excluded <- if ("source_type" %in% cols) mapping$source_type %in% c("helper", "merge_key") else FALSE
  candidate <- !excluded & !is.na(mapping$final_variable_name) & nzchar(trimws(mapping$final_variable_name))
  if (!any(candidate)) return(empty_findings())
  valid_names <- definition_names_for_exam(definition, exam)
  bad <- candidate & !(trimws(mapping$final_variable_name) %in% valid_names)
  if (!any(bad)) return(empty_findings())
  r <- which(bad)
  new_finding(
    "definition_orphan_variable", "error", exam = exam, row = r, column = "final_variable_name",
    message = sprintf(
      "final_variable_name '%s' does not match any variable in the active harmonization definition (exam %s)",
      mapping$final_variable_name[r], as.character(exam)
    )
  )
}

#' Final names usable for coverage (helper/merge_key rows never produce a
#' final column)
#' @keywords internal
#' @noRd
covered_final_names <- function(mapping, cols) {
  excluded <- if ("source_type" %in% cols) mapping$source_type %in% c("helper", "merge_key") else FALSE
  has_name <- !is.na(mapping$final_variable_name) & nzchar(trimws(mapping$final_variable_name))
  trimws(mapping$final_variable_name[!excluded & has_name])
}

#' Per-variable coverage warnings for the definition's UNCATEGORIZED
#' variables; categorized variables are summarized per category by
#' [check_category_coverage()] instead (milestone 10), so a legacy
#' uncategorized definition behaves exactly as before.
#' @keywords internal
#' @noRd
check_definition_coverage <- function(mapping, definition, exam, cols) {
  mapped_names <- covered_final_names(mapping, cols)
  var_category <- vapply(definition$variables, function(v) v$category %||% NA_character_, character(1))
  valid_names <- definition_names_for_exam(definition, exam)[is.na(var_category)]
  uncovered <- setdiff(valid_names, mapped_names)
  if (length(uncovered) == 0) return(empty_findings())
  new_finding(
    "definition_uncovered_variable", "warning", exam = exam, column = "final_variable_name",
    message = sprintf("target variable '%s' is not covered by any mapping row for this exam", uncovered)
  )
}

#' Per-category coverage of a categorized definition (milestone 10, D14):
#' one warning per incompletely covered category ("category anthropometry:
#' 0/6 variables mapped ..."), instead of a wall of per-variable misses. The
#' core category is auto-generated (D15) and always treated as satisfied.
#' @keywords internal
#' @noRd
check_category_coverage <- function(mapping, definition, exam, cols) {
  var_category <- vapply(definition$variables, function(v) v$category %||% NA_character_, character(1))
  categories <- setdiff(unique(var_category[!is.na(var_category)]), CORE_CATEGORY_NAME)
  if (length(categories) == 0) return(empty_findings())

  mapped_names <- covered_final_names(mapping, cols)
  expanded <- definition_names_for_exam(definition, exam)

  findings <- empty_findings()
  for (category in categories) {
    targets <- expanded[!is.na(var_category) & var_category == category]
    missing <- setdiff(targets, mapped_names)
    if (length(missing) == 0) next
    findings <- bind_findings(findings, new_finding(
      "category_uncovered", "warning", exam = exam, column = "final_variable_name",
      message = sprintf(
        "category %s: %d/%d variables mapped for this exam (missing: %s)",
        category, length(targets) - length(missing), length(targets),
        paste(missing, collapse = ", ")
      )
    ))
  }
  findings
}

#' Mapping categories must exist in the active definition, and only the
#' app's own auto-generated rows (marked with [CORE_MAPPING_NOTE]) may claim
#' the core dbGAP_variables category (D14/D15).
#' @keywords internal
#' @noRd
check_category_known <- function(mapping, definition, exam) {
  category <- trimws(mapping$category)
  has_category <- !is.na(category) & nzchar(category)
  if (!any(has_category)) return(empty_findings())

  known <- tryCatch(definition_categories(definition), error = function(e) character(0))
  note <- mapping$note
  is_auto_core <- !is.na(note) & startsWith(trimws(note), CORE_MAPPING_NOTE)

  unknown <- has_category & !(category %in% known)
  user_core <- has_category & category == CORE_CATEGORY_NAME & !is_auto_core

  bind_findings(
    if (any(unknown)) {
      r <- which(unknown)
      new_finding(
        "category_unknown", "error", exam = exam, row = r, column = "category",
        message = sprintf(
          "mapping category '%s' is not a category of the active definition%s",
          category[r],
          if (length(known) == 0) " (the definition has no categorized variables)" else
            sprintf(" (known: %s)", paste(known, collapse = ", "))
        )
      )
    } else NULL,
    if (any(user_core)) {
      r <- which(user_core)
      new_finding(
        "category_core_user_supplied", "error", exam = exam, row = r, column = "category",
        message = sprintf(
          "rows for the core '%s' category are auto-generated from the project configuration (D15); remove them from the uploaded CSV",
          CORE_CATEGORY_NAME
        )
      )
    } else NULL
  )
}

#' @keywords internal
#' @noRd
check_final_name_unique <- function(mapping, exam, cols) {
  excluded <- if ("source_type" %in% cols) mapping$source_type %in% c("helper", "merge_key") else FALSE
  has_name <- !is.na(mapping$final_variable_name) & nzchar(trimws(mapping$final_variable_name))
  idx <- which(!excluded & has_name)
  if (length(idx) == 0) return(empty_findings())

  names_trimmed <- trimws(mapping$final_variable_name[idx])
  dup_names <- unique(names_trimmed[duplicated(names_trimmed) | duplicated(names_trimmed, fromLast = TRUE)])
  if (length(dup_names) == 0) return(empty_findings())

  findings <- empty_findings()
  for (nm in dup_names) {
    rows_for_name <- idx[names_trimmed == nm]
    findings <- bind_findings(findings, new_finding(
      "row_duplicate_final_name", "error", exam = exam, row = rows_for_name, column = "final_variable_name",
      message = sprintf("final_variable_name '%s' is duplicated across rows %s", nm, paste(rows_for_name, collapse = ", "))
    ))
  }
  findings
}

#' @keywords internal
#' @noRd
check_final_name_valid_r <- function(mapping, exam) {
  candidate <- !is.na(mapping$final_variable_name) & nzchar(mapping$final_variable_name)
  if (!any(candidate)) return(empty_findings())
  bad <- candidate & make.names(mapping$final_variable_name) != mapping$final_variable_name
  if (!any(bad)) return(empty_findings())
  r <- which(bad)
  new_finding(
    "row_invalid_r_name", "error", exam = exam, row = r, column = "final_variable_name",
    message = sprintf(
      "final_variable_name '%s' is not a syntactically valid R name (would become '%s')",
      mapping$final_variable_name[r], make.names(mapping$final_variable_name[r])
    )
  )
}

#' @keywords internal
#' @noRd
check_note_flags <- function(mapping, exam) {
  pattern <- paste(NOTE_FLAG_KEYWORDS, collapse = "|")
  bad <- !is.na(mapping$note) & grepl(pattern, mapping$note, ignore.case = TRUE)
  if (!any(bad)) return(empty_findings())
  r <- which(bad)
  new_finding(
    "row_note_flagged", "warning", exam = exam, row = r, column = "note",
    message = sprintf('note contains a caution flag: "%s"', mapping$note[r])
  )
}
