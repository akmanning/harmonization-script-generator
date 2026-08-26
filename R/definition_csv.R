#' Flat CSV columns for a harmonization definition
#'
#' `example_exam1` is accepted on import but not stored (it is 100%
#' mechanically derivable from `name` + `visit_placeholder`, substituting
#' exam 1) and is regenerated on export.
#' @keywords internal
#' @noRd
DEFINITION_CSV_COLUMNS <- c(
  "variable_pattern", "exam_specific", "type", "description", "units",
  "coding", "missing_convention", "conditional_rules"
)

#' Import a flat harmonization-definition CSV into the YAML definition shape
#'
#' Generic, format-only conversion (SPEC section 2.3): no trait- or
#' cohort-specific knowledge here. It maps each CSV row's mechanical columns
#' 1:1 into a variable entry; it does not attempt to infer `tags`,
#' `derivation`, or `blanking_rules` from free text, since that requires
#' domain knowledge of the specific trait list being imported (see
#' `data-raw/convert_topmed_prediabetes_v1.7.R` for a worked example of doing
#' that enrichment for one specific instance, outside this generic function).
#'
#' @param path path to a flat definition CSV with columns
#'   `variable_pattern, example_exam1, exam_specific, type, description,
#'   units, coding, missing_convention, conditional_rules` (`example_exam1`
#'   is optional and ignored if present; an optional `category` column
#'   populates each variable's `category` field)
#' @param name study harmonization name (SPEC section 2.3); exactly one of
#'   `name` or `category_name` must be given
#' @param version harmonization version (required)
#' @param date,contacts,label,output_file_pattern,visit_placeholder,missing_codes
#'   remaining `harmonization` metadata fields; `output_file_pattern` defaults
#'   to `"{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}"` and
#'   `visit_placeholder` to `"_EX"`
#' @param category_name if given (instead of `name`), produces a
#'   category-level definition (decision D8); `output_file_pattern` is
#'   study-level only (D11) and must not be supplied alongside it
#' @param validate if `TRUE` (default), calls [assert_valid_definition()] before returning
#' @return a harmonization definition list
#' @export
import_definition_csv <- function(path, name = NULL, version, date = NULL, contacts = NULL,
                                   label = NULL,
                                   output_file_pattern = "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}",
                                   visit_placeholder = "_EX",
                                   missing_codes = list(categorical = "-9", continuous = NA),
                                   category_name = NULL,
                                   validate = TRUE) {
  if (is.null(name) == is.null(category_name)) {
    stop("Exactly one of 'name' (study definition) or 'category_name' (category definition) must be given", call. = FALSE)
  }
  if (!is.null(category_name)) {
    if (!missing(output_file_pattern)) {
      stop("'output_file_pattern' is study-level only and cannot be set on a category definition", call. = FALSE)
    }
    output_file_pattern <- NULL
  }

  raw <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()), progress = FALSE)

  missing_cols <- setdiff(DEFINITION_CSV_COLUMNS, names(raw))
  if (length(missing_cols) > 0) {
    stop("Definition CSV is missing required column(s): ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  variables <- lapply(seq_len(nrow(raw)), function(i) build_variable_from_csv_row(raw[i, ]))

  def <- list(
    harmonization = compact(list(
      name = name,
      category_name = category_name,
      version = as.character(version),
      date = date,
      contacts = contacts,
      label = label,
      output_file_pattern = output_file_pattern,
      visit_placeholder = visit_placeholder,
      missing_codes = missing_codes
    )),
    variables = variables
  )

  if (validate) assert_valid_definition(def)
  def
}

#' @keywords internal
#' @noRd
build_variable_from_csv_row <- function(row) {
  exam_specific_raw <- trimws(row$exam_specific)
  is_yes_no <- !is.na(exam_specific_raw) && tolower(exam_specific_raw) %in% c("yes", "no")

  compact(list(
    name = na_to_null(row$variable_pattern),
    exam_specific = !is.na(exam_specific_raw) && tolower(exam_specific_raw) == "yes",
    exam_specific_note = if (!is_yes_no) exam_specific_raw else NULL,
    type = na_to_null(tolower(trimws(row$type))),
    description = na_to_null(row$description),
    units = na_to_null(row$units),
    coding = parse_coding_cell(row$coding),
    missing_convention = na_to_null(row$missing_convention),
    conditional_rules = na_to_null(row$conditional_rules),
    category = if ("category" %in% names(row)) na_to_null(row$category) else NULL
  ))
}

na_to_null <- function(x) if (length(x) == 1 && is.na(x)) NULL else x

#' Parse a definition CSV `coding` cell
#'
#' `"0 = No; 1 = Yes"` becomes the ordered map `list("0" = "No", "1" = "Yes")`.
#' A cell that isn't cleanly `code = label` segments throughout (e.g. a
#' free-text placeholder like `'e.g. "ARIC", "FHS"'`) is kept as the raw
#' string - `coding` is deliberately polymorphic (map or string) rather than
#' forcing non-coded text into a fake map.
#'
#' @param cell a single CSV cell value (or `NA`)
#' @return `NULL`, a named list, or a character scalar
#' @export
parse_coding_cell <- function(cell) {
  if (is.na(cell) || !nzchar(trimws(cell))) return(NULL)
  segments <- trimws(strsplit(cell, ";")[[1]])
  segments <- segments[nzchar(segments)]
  matches <- regmatches(segments, regexec("^([^=]+?)\\s*=\\s*(.+)$", segments))
  all_matched <- all(vapply(matches, length, integer(1)) == 3)
  if (!all_matched) return(cell)
  codes <- vapply(matches, `[`, character(1), 2)
  labels <- vapply(matches, `[`, character(1), 3)
  stats::setNames(as.list(labels), codes)
}

#' Export a harmonization definition to a flat CSV
#'
#' The inverse of [import_definition_csv()], for "sharing with the working
#' group" (SPEC section 2.3). Only the flat, per-variable columns round-trip
#' through CSV - `tags`, `derivation`, and `blanking_rules` are a YAML-only
#' enrichment layer with no flat-CSV column to hold them (SPEC's CSV format
#' has 9 columns; it was never meant to carry the rule-engine structure).
#' A trailing `category` column is appended only when at least one variable
#' carries a `category` field, so uncategorized definitions keep the legacy
#' 9-column layout byte-for-byte.
#'
#' @param def a harmonization definition list
#' @param path destination CSV file path
#' @param validate if `TRUE` (default), calls [assert_valid_definition()] before writing
#' @return `path`, invisibly
#' @export
export_definition_csv <- function(def, path, validate = TRUE) {
  if (validate) assert_valid_definition(def)
  visit_placeholder <- def$harmonization$visit_placeholder %||% "_EX"

  rows <- lapply(def$variables, function(v) {
    exam_specific_cell <- if (!is.null(v$exam_specific_note)) {
      v$exam_specific_note
    } else if (isTRUE(v$exam_specific)) "Yes" else "No"

    example_exam1 <- if (isTRUE(v$exam_specific) && endsWith(v$name, visit_placeholder)) {
      paste0(substr(v$name, 1, nchar(v$name) - nchar(visit_placeholder)), "_1")
    } else {
      v$name
    }

    data.frame(
      variable_pattern = v$name,
      example_exam1 = example_exam1,
      exam_specific = exam_specific_cell,
      type = capitalize(v$type),
      description = v$description %||% NA_character_,
      units = v$units %||% NA_character_,
      coding = format_coding_cell(v$coding),
      missing_convention = v$missing_convention %||% NA_character_,
      conditional_rules = v$conditional_rules %||% NA_character_,
      category = v$category %||% NA_character_,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  if (all(is.na(out$category))) out$category <- NULL
  readr::write_csv(out, path, na = "")
  invisible(path)
}

#' @keywords internal
#' @noRd
format_coding_cell <- function(coding) {
  if (is.null(coding)) return(NA_character_)
  if (is.character(coding) && is.null(names(coding))) return(coding)
  paste(sprintf("%s = %s", names(coding), unlist(coding, use.names = FALSE)), collapse = "; ")
}

capitalize <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(x)) return(x)
  paste0(toupper(substring(x, 1, 1)), substring(x, 2))
}

# NULL-coalesce; defined locally rather than relying on base R's %||%
# (only available from R 4.4) since DESCRIPTION supports R >= 4.1.
`%||%` <- function(x, y) if (is.null(x)) y else x

compact <- function(x) x[!vapply(x, is.null, logical(1))]
