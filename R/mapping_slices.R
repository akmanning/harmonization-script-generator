# Category-specific exam-mapping slices (milestone 10, D14/D15).
#
# state$mappings keeps one entry per exam. Each entry holds one or more
# category "slices" (one uploaded CSV each) plus the COMPOSED mapping the
# rest of the app consumes: the entry-level `name`/`path`/`parsed`/
# `validation` fields keep exactly their pre-milestone-10 meaning, so every
# downstream consumer (Mapping review, Rule editor, Generate, Coverage) sees
# one mapping frame per exam as before - only upload/validation code knows
# about slices.

#' Slice key used for a mapping with no category (legacy files)
#' @export
UNCATEGORIZED_SLICE <- "(uncategorized)"

#' Note marker carried by auto-generated core mapping rows (D15)
#'
#' [check_category_known()] uses it to tell the app's own core rows apart
#' from user-authored rows claiming the core category (which are rejected).
#' @export
CORE_MAPPING_NOTE <- "Auto-generated core mapping row"

#' Auto-generated mapping rows for the core dbGAP_variables category (D15)
#'
#' The core category's variables are never user-mapped: `Cohort`,
#' `Cohort_Phase`, and `Cohort_ID` are constants from the project
#' configuration, and `dbGaP_Subject_ID` / `Subject_ID` come from the
#' Subject-ID linkage machinery (the linkage dataset's subject-ID column,
#' `source_type = "merge_key"`; the extraction plan merges the linkage file
#' by configuration, so these rows need no phv accessions). Prepending these
#' rows to a composed exam mapping is what lets coverage and validation
#' treat the core category as satisfied.
#'
#' @param config a project configuration list (see [read_project_config()]);
#'   `NULL` gives zero rows
#' @param exam exam identifier (unused today; part of the signature so
#'   cohort-specific per-exam sources can be added later)
#' @return a data.frame with exactly [MAPPING_CSV_COLUMNS] (0 rows if
#'   `config` is `NULL`)
#' @export
core_mapping_rows <- function(config, exam) {
  empty <- as.data.frame(
    stats::setNames(rep(list(character(0)), length(MAPPING_CSV_COLUMNS)), MAPPING_CSV_COLUMNS),
    stringsAsFactors = FALSE
  )
  if (is.null(config)) return(empty)

  p <- config$project
  constant_row <- function(final_name, type, value) {
    data.frame(
      accession = p$study_accession %||% NA_character_,
      cohort_label = p$cohort_label %||% NA_character_,
      dataset_accession = NA_character_, dataset_name = NA_character_,
      dataset_description = NA_character_, variable_accession = NA_character_,
      variable_name = NA_character_, variable_description = NA_character_,
      useTF = "TRUE", needs_derived = "N",
      final_variable_name = final_name, final_data_type = type,
      source_type = "constant",
      note = sprintf('%s: constant "%s"', CORE_MAPPING_NOTE, value %||% "N/A"),
      category = CORE_CATEGORY_NAME,
      stringsAsFactors = FALSE
    )[, MAPPING_CSV_COLUMNS]
  }

  rows <- rbind(
    constant_row("Cohort", "string", p$cohort_label),
    constant_row("Cohort_Phase", "categorical", p$phase_label),
    constant_row("Cohort_ID", "categorical", p$study_accession)
  )

  lk <- config$linkage
  if (!is.null(lk)) {
    linkage_row <- function(final_name) {
      data.frame(
        accession = p$study_accession %||% NA_character_,
        cohort_label = p$cohort_label %||% NA_character_,
        dataset_accession = lk$dataset_accession, dataset_name = lk$dataset_name,
        dataset_description = "Subject-ID linkage dataset",
        variable_accession = NA_character_,
        variable_name = lk$subject_id_column,
        variable_description = NA_character_,
        useTF = "TRUE", needs_derived = "N",
        final_variable_name = final_name, final_data_type = "character",
        source_type = "merge_key",
        note = sprintf("%s: from the Subject-ID linkage configuration", CORE_MAPPING_NOTE),
        category = CORE_CATEGORY_NAME,
        stringsAsFactors = FALSE
      )[, MAPPING_CSV_COLUMNS]
    }
    rows <- rbind(rows, linkage_row("dbGaP_Subject_ID"), linkage_row("Subject_ID"))
  }
  rows
}

#' The state$mappings slice key for a parsed mapping
#' @param parsed a [parse_mapping_csv()] result
#' @return its category, or [UNCATEGORIZED_SLICE] for a legacy file
#' @export
mapping_slice_key <- function(parsed) {
  category <- parsed$category %||% NA_character_
  if (is.na(category)) UNCATEGORIZED_SLICE else category
}

#' @keywords internal
#' @noRd
slice_category <- function(slice) slice$parsed$category %||% NA_character_

#' Compose an exam's category slices into one state$mappings entry
#'
#' The single-uncategorized-slice case (the legacy workflow) passes through
#' untouched: the entry's `path` stays the uploaded file itself, so
#' generation stays byte-identical. With categorized or multiple slices, the
#' composed frame - [core_mapping_rows()] (when the active definition
#' includes the core category), then each slice's rows in order - is written
#' to `composed_exam<N>.csv` in `dir`, which becomes the entry `path` (the
#' file on disk is always what generation re-parses).
#'
#' @param slices a named list of slice entries (each
#'   `list(name, path, parsed, validation)`), keyed by [mapping_slice_key()]
#' @param definition the active harmonization definition
#' @param config the active project configuration (or `NULL`; needed for the
#'   auto-generated core rows)
#' @param exam exam identifier
#' @param dir directory for the composed working CSV; defaults to the first
#'   slice's directory
#' @param con optional open catalog connection passed to [validate_mapping()]
#' @return a state$mappings entry: `name`, `path`, `parsed`, `validation`
#'   (all describing the composed mapping), plus `slices`
#' @export
compose_mapping_entry <- function(slices, definition, config, exam, dir = NULL, con = NULL) {
  stopifnot(length(slices) > 0)
  categorized <- any(vapply(slices, function(s) !is.na(slice_category(s)), logical(1)))

  if (length(slices) == 1 && !categorized) {
    s <- slices[[1]]
    return(list(
      name = s$name, path = s$path, parsed = s$parsed,
      validation = validate_mapping(s$parsed, definition, con = con),
      slices = slices
    ))
  }

  frames <- lapply(unname(slices), function(s) s$parsed$data[, MAPPING_CSV_COLUMNS, drop = FALSE])
  data <- do.call(rbind, frames)

  definition_cats <- tryCatch(definition_categories(definition), error = function(e) character(0))
  if (categorized && !is.null(config) && CORE_CATEGORY_NAME %in% definition_cats) {
    data <- rbind(core_mapping_rows(config, exam), data)
  }
  rownames(data) <- NULL

  dir <- dir %||% dirname(slices[[1]]$path)
  path <- file.path(dir, sprintf("composed_exam%s.csv", exam))
  readr::write_csv(data, path, na = "")

  parsed <- list(
    data = data,
    exam = slices[[1]]$parsed$exam,
    category = NA_character_,
    encoding = "UTF-8",
    columns_present = MAPPING_CSV_COLUMNS,
    findings = do.call(bind_findings, c(list(empty_findings()),
                                        lapply(unname(slices), function(s) s$parsed$findings)))
  )

  list(
    name = sprintf("exam %s (composed from %d file%s)", exam, length(slices),
                   if (length(slices) > 1) "s" else ""),
    path = path,
    parsed = parsed,
    validation = validate_mapping(parsed, definition, con = con),
    slices = slices
  )
}

#' Rebuild a state$mappings entry from an entry that may predate slices
#'
#' Backward-compat shim: an old-shaped entry (no `slices` field) is treated
#' as its own single slice.
#' @keywords internal
#' @noRd
entry_slices <- function(entry) {
  entry$slices %||% stats::setNames(
    list(list(name = entry$name, path = entry$path, parsed = entry$parsed,
              validation = entry$validation)),
    mapping_slice_key(entry$parsed)
  )
}

#' Append one mapping row to an exam entry and recompose
#'
#' The Mapping review insert flow: the row goes into the exam's
#' uncategorized slice (created on first use for a fully categorized exam),
#' the slice's CSV on disk is rewritten (the file stays the source of
#' truth), and the entry is recomposed and revalidated.
#'
#' @param entry a state$mappings entry
#' @param row a one-row mapping data.frame (see [mapping_row_from_detail()])
#' @param definition,config the active definition and project configuration
#' @param con optional open catalog connection
#' @return the updated entry
#' @export
mapping_entry_insert_row <- function(entry, row, definition, config, con = NULL) {
  slices <- entry_slices(entry)
  exam <- entry$parsed$exam

  slice <- slices[[UNCATEGORIZED_SLICE]]
  if (is.null(slice)) {
    path <- file.path(dirname(entry$path), sprintf("inserted_rows_exam%s.csv", exam))
    data <- row[, MAPPING_CSV_COLUMNS, drop = FALSE]
    name <- basename(path)
  } else {
    path <- slice$path
    data <- rbind(slice$parsed$data[, MAPPING_CSV_COLUMNS, drop = FALSE],
                  row[, MAPPING_CSV_COLUMNS, drop = FALSE])
    name <- slice$name
  }
  readr::write_csv(data, path, na = "")
  parsed <- parse_mapping_csv(path, exam = exam)
  slices[[UNCATEGORIZED_SLICE]] <- list(
    name = name, path = path, parsed = parsed,
    validation = validate_mapping(parsed, definition, con = con)
  )
  compose_mapping_entry(slices, definition, config, exam,
                        dir = dirname(entry$path), con = con)
}
