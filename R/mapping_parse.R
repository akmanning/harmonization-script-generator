#' Variable mapping CSV column schema (SPEC section 2.1)
#'
#' `category` is the D14 addition: optional, so the legacy 14-column files
#' stay parseable (its absence is an `info` finding, never an error).
#' @export
MAPPING_CSV_COLUMNS <- c(
  "accession", "cohort_label", "dataset_accession", "dataset_name", "dataset_description",
  "variable_accession", "variable_name", "variable_description", "useTF", "needs_derived",
  "final_variable_name", "final_data_type", "source_type", "note", "category"
)

#' `source_type` controlled vocabulary (SPEC section 2.1)
#' @export
SOURCE_TYPE_VALUES <- c(
  "dbgap_variable", "derived", "constant", "not_available", "merge_key", "helper"
)

#' Parse a variable mapping CSV (SPEC section 2.1)
#'
#' Reads one exam's mapping CSV, detecting and warning on non-UTF-8 encoding
#' (re-reading the file with the detected encoding rather than failing),
#' stripping trailing wholly-blank rows, and checking the column schema and
#' `source_type` vocabulary. None of these problems stop parsing - they are
#' returned as structured findings alongside the data, exactly like the
#' problems [validate_mapping()] finds, so a badly-formed legacy file still
#' parses far enough to be validated and reported on.
#'
#' @param path path to a mapping CSV
#' @param exam exam identifier (e.g. `4`); if `NULL` (default), inferred from
#'   the filename (a `Exam[_ ]<N>` token, case-insensitive), `NA` if none found
#' @param category the mapping's harmonization category (D14); if `NULL`
#'   (default), taken from an explicit `category` column when one is present
#'   (the single unique non-blank value; explicit column wins), otherwise
#'   inferred from a `..._exam<N>_<category>.csv` filename, `NA` for a legacy
#'   uncategorized file
#' @return a list:
#'   * `data` - data.frame with exactly [MAPPING_CSV_COLUMNS] (missing source
#'     columns filled with `NA`), trailing blank rows removed
#'   * `exam` - the resolved exam identifier
#'   * `category` - the resolved category (`NA` for a legacy file)
#'   * `encoding` - the encoding the file was actually read with
#'   * `columns_present` - which [MAPPING_CSV_COLUMNS] were actually in the
#'     source file (vs. filled in as all-`NA`)
#'   * `findings` - a findings data.frame (parse-level problems only)
#' @export
parse_mapping_csv <- function(path, exam = NULL, category = NULL) {
  if (is.null(exam)) exam <- infer_exam_from_filename(path)

  encoding <- detect_mapping_encoding(path)
  non_utf8 <- !(toupper(encoding) %in% c("UTF-8", "ASCII"))
  locale <- readr::locale(encoding = if (non_utf8) encoding else "UTF-8")

  # trim_ws = FALSE: leading/trailing whitespace in a cell (e.g. a
  # leading-space final_variable_name) is exactly the kind of analyst typo
  # the validator needs to see and flag, not have silently cleaned away by
  # the parser. Every comparison below trims explicitly where whitespace
  # genuinely shouldn't matter (e.g. matching a variable name).
  raw <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    locale = locale,
    progress = FALSE,
    trim_ws = FALSE
  )
  raw <- strip_trailing_blank_rows(as.data.frame(raw, stringsAsFactors = FALSE))

  columns_present <- intersect(MAPPING_CSV_COLUMNS, names(raw))
  missing_cols <- setdiff(MAPPING_CSV_COLUMNS, names(raw))

  findings <- empty_findings()

  if (non_utf8) {
    findings <- bind_findings(findings, new_finding(
      "parse_non_utf8_encoding", "warning", exam = exam,
      message = sprintf(
        "%s is not valid UTF-8 (detected encoding: %s); re-read using that encoding. Re-save as UTF-8 to remove this warning.",
        basename(path), encoding
      )
    ))
  }

  # `category` is optional (D14): a legacy 14-column file parses with an
  # info finding, never an error
  missing_required <- setdiff(missing_cols, "category")
  if (length(missing_required) > 0) {
    findings <- bind_findings(findings, new_finding(
      "parse_missing_columns", "error", exam = exam,
      message = sprintf("Missing required column(s): %s", paste(missing_required, collapse = ", "))
    ))
  }
  if ("category" %in% missing_cols && is.null(category)) {
    inferred <- infer_category_from_filename(path)
    if (is.na(inferred)) {
      findings <- bind_findings(findings, new_finding(
        "parse_no_category", "info", exam = exam,
        message = "legacy mapping file (no 'category' column and no '..._exam<N>_<category>.csv' filename); parsed as uncategorized"
      ))
    }
  }
  for (col in missing_cols) raw[[col]] <- NA_character_
  raw <- raw[, MAPPING_CSV_COLUMNS, drop = FALSE]

  # resolve the slice-level category: explicit argument, then explicit
  # column (which wins over the filename, D14), then filename inference
  if (is.null(category)) {
    cat_vals <- unique(trimws(raw$category))
    cat_vals <- cat_vals[!is.na(cat_vals) & nzchar(cat_vals)]
    category <- if (length(cat_vals) == 1) {
      cat_vals
    } else if (length(cat_vals) > 1) {
      NA_character_ # multi-category file: rows keep their values, no single slice category
    } else {
      infer_category_from_filename(path)
    }
  }
  if (!is.na(category) && all(is.na(raw$category) | !nzchar(trimws(raw$category)))) {
    raw$category[seq_len(nrow(raw))] <- category
  }

  if ("source_type" %in% columns_present) {
    st <- trimws(raw$source_type)
    bad <- !is.na(st) & nzchar(st) & !(st %in% SOURCE_TYPE_VALUES)
    if (any(bad)) {
      r <- which(bad)
      findings <- bind_findings(findings, new_finding(
        "parse_invalid_source_type", "error", exam = exam, row = r, column = "source_type",
        message = sprintf(
          "Invalid source_type '%s' (must be one of: %s)",
          raw$source_type[r], paste(SOURCE_TYPE_VALUES, collapse = ", ")
        )
      ))
    }
  }

  list(
    data = raw,
    exam = exam,
    category = category,
    encoding = encoding,
    columns_present = columns_present,
    findings = findings
  )
}

#' Infer a mapping CSV's category from its filename (D14)
#'
#' Matches the `..._exam<N>_<category>.csv` naming convention (e.g.
#' `ministudy_exam4_glycemic.csv` gives `"glycemic"`). Deliberately requires
#' the exam number to follow `exam` with no separator, so legacy names like
#' `ARIC_Exam_4_dbGaP_variables_revised.csv` do NOT match (they stay
#' uncategorized). An explicit `category` column wins over the filename.
#'
#' @param path file path
#' @return the category string, or `NA_character_` if the name doesn't match
#' @export
infer_category_from_filename <- function(path) {
  m <- regmatches(basename(path), regexec("[Ee]xam([0-9]+)_([A-Za-z][A-Za-z0-9_]*)\\.csv$", basename(path)))[[1]]
  if (length(m) == 3) m[3] else NA_character_
}

#' Detect a mapping CSV's encoding
#'
#' Pure-ASCII and valid-UTF-8 files report `"UTF-8"`; anything else reports
#' the top guess from [readr::guess_encoding()] (e.g. `"windows-1252"`),
#' which [parse_mapping_csv()] then re-reads the file with.
#' @param path file path
#' @return a character scalar encoding name
#' @keywords internal
#' @noRd
detect_mapping_encoding <- function(path) {
  guesses <- readr::guess_encoding(path)
  if (nrow(guesses) == 0 || toupper(guesses$encoding[1]) %in% c("UTF-8", "ASCII")) {
    return("UTF-8")
  }
  guesses$encoding[1]
}

#' Infer an exam number from a mapping CSV's filename
#' @param path file path
#' @return an integer exam number, or `NA_integer_` if no `Exam[_ ]<N>` token found
#' @keywords internal
#' @noRd
infer_exam_from_filename <- function(path) {
  fn <- basename(path)
  m <- regmatches(fn, regexpr("[Ee]xam[_ ]?([0-9]+)", fn))
  if (length(m) == 0 || !nzchar(m)) return(NA_integer_)
  as.integer(regmatches(m, regexpr("[0-9]+", m)))
}

#' Drop wholly-blank rows from the tail of a parsed mapping data.frame
#'
#' Only trims the contiguous run of blank rows at the end (an Excel-export
#' artifact); a blank row in the middle of the data is left alone, since that
#' is a data problem rather than a formatting one.
#' @param df a data.frame of character columns
#' @return `df` with trailing all-blank rows removed
#' @keywords internal
#' @noRd
strip_trailing_blank_rows <- function(df) {
  if (nrow(df) == 0) return(df)
  is_blank_row <- apply(df, 1, function(r) all(is.na(r) | !nzchar(trimws(r))))
  last_non_blank <- max(c(0, which(!is_blank_row)))
  df[seq_len(last_non_blank), , drop = FALSE]
}
