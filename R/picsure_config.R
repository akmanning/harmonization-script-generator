#' Trait-data acquisition methods (decision D16)
#'
#' The generated extraction script obtains the mapped trait variables one of
#' two ways: `"dbgap_files"` (the original method - consent-group phenotype
#' files copied from a bucket/local directory) or `"picsure"` (the PIC-SURE
#' API, through the `picsure` R adapter,
#' <https://github.com/hms-dbmi/pic-sure-r-adapter-hpds>). Everything
#' downstream of extraction - the raw dataframe's schema, the cleaning
#' script, the output data dictionary - is the same for both.
#' @export
TRAIT_SOURCE_METHODS <- c("dbgap_files", "picsure")

#' Default PIC-SURE concept-path template
#'
#' PIC-SURE addresses every phenotype variable by a backslash-delimited
#' concept path. For dbGaP-derived studies on BioData Catalyst the shape is
#' `\\phs000280\\pht004063\\phv00204712\\BMI01\\` (unversioned accessions,
#' then the VARNAME). Placeholders: `{phs}` (e.g. `phs000280`), `{pht_base}`
#' (`pht004063`), `{phv_base}` (`phv00204712`), `{VARNAME}`, `{DATASET}`.
#' Editable per project because platforms differ; the generated script checks
#' every path against what PIC-SURE actually returns and fails loudly (with
#' dictionary suggestions) when one does not exist.
#' @export
DEFAULT_PICSURE_CONCEPT_TEMPLATE <- "\\{phs}\\{pht_base}\\{phv_base}\\{VARNAME}\\"

#' Placeholders a PIC-SURE concept-path template may use
#' @keywords internal
#' @noRd
PICSURE_TEMPLATE_PLACEHOLDERS <- c("phs", "pht_base", "phv_base", "VARNAME", "DATASET")

#' PIC-SURE platforms offered in the Project tab
#'
#' The member names of the adapter's `picsure::Platform` enum (v2.0.0). The
#' form also accepts any full `https://` URL for an unlisted deployment.
#' @export
PICSURE_KNOWN_PLATFORMS <- c(
  "BDC_AUTHORIZED", "BDC_OPEN", "BDC_DEV_AUTHORIZED", "BDC_DEV_OPEN",
  "BDC_PREDEV_AUTHORIZED", "BDC_PREDEV_OPEN", "NHANES_AUTHORIZED", "NHANES_OPEN"
)

#' Default name of the environment variable holding the PIC-SURE token
#' @export
DEFAULT_PICSURE_TOKEN_ENV <- "PICSURE_TOKEN"

#' The configured trait-data acquisition method
#'
#' @param config a project configuration list
#' @return `"dbgap_files"` (also when the config predates D16 and has no
#'   `trait_source` block) or `"picsure"`
#' @export
trait_source_method <- function(config) {
  method <- config$trait_source$method
  if (is.null(method) || !nzchar(trimws(as.character(method)))) "dbgap_files" else trimws(method)
}

#' Validate the PIC-SURE block of a project configuration
#'
#' The block is only *required* when PIC-SURE is the active method (or chosen
#' at generation time); [validate_project_config()] calls this when the
#' config's own `trait_source.method` is `"picsure"`, and [generate_scripts()]
#' calls it when `trait_source = "picsure"` is requested.
#'
#' Fields (all under `picsure:`): `platform` (required; a `picsure::Platform`
#' member name such as `BDC_AUTHORIZED`, or a full `https://` URL),
#' `token_env` (name of the environment variable that holds the personal
#' access token at run time; default `PICSURE_TOKEN`), `token_file`
#' (optional path read at run time when the variable is unset),
#' `concept_path_template` (default [DEFAULT_PICSURE_CONCEPT_TEMPLATE]),
#' `subject_id_concept` and `dbgap_subject_id_concept` (optional concept paths
#' whose per-participant values supply `Subject_ID` and `dbGaP_Subject_ID`).
#' The token itself is never stored in the configuration.
#'
#' @param config a project configuration list
#' @return a list: `valid` (logical) and `errors` (character vector)
#' @export
validate_picsure_config <- function(config) {
  errors <- character(0)
  ps <- config$picsure
  if (is.null(ps)) {
    return(list(valid = FALSE, errors = paste0(
      "picsure: missing 'picsure' block (platform, token_env, ...) - required when ",
      "trait data comes from PIC-SURE"
    )))
  }
  blank <- function(x) is.null(x) || !nzchar(trimws(as.character(x)))

  if (blank(ps$platform)) {
    errors <- c(errors, "picsure.platform: required (e.g. BDC_AUTHORIZED or an https:// URL)")
  } else if (!grepl("^[A-Z][A-Z0-9_]*$", ps$platform) && !grepl("^https?://", ps$platform)) {
    errors <- c(errors, sprintf(
      paste0("picsure.platform: must be a picsure::Platform member name (e.g. 'BDC_AUTHORIZED', ",
             "upper-case) or a full URL - platform labels like 'BDC Authorized' are not accepted (got '%s')"),
      ps$platform
    ))
  }

  if (blank(ps$token_env) && blank(ps$token_file)) {
    errors <- c(errors, "picsure.token_env: give the environment variable that holds the token (or a token_file)")
  } else if (!blank(ps$token_env) && !grepl("^[A-Za-z_][A-Za-z0-9_]*$", ps$token_env)) {
    errors <- c(errors, sprintf(
      "picsure.token_env: must be an environment-variable NAME, not the token itself (got a value that is not a valid name)"
    ))
  }

  template <- ps$concept_path_template %||% DEFAULT_PICSURE_CONCEPT_TEMPLATE
  found <- gsub("[{}]", "", regmatches(template, gregexpr("\\{(\\w+)\\}", template))[[1]])
  unknown <- setdiff(found, PICSURE_TEMPLATE_PLACEHOLDERS)
  if (length(unknown) > 0) {
    errors <- c(errors, sprintf(
      "picsure.concept_path_template: unknown placeholder(s) %s (allowed: %s)",
      paste0("{", unknown, "}", collapse = ", "),
      paste0("{", PICSURE_TEMPLATE_PLACEHOLDERS, "}", collapse = ", ")
    ))
  }
  if (!("VARNAME" %in% found) && !("phv_base" %in% found)) {
    errors <- c(errors,
      "picsure.concept_path_template: must contain {VARNAME} or {phv_base} so each variable gets its own path")
  }

  list(valid = length(errors) == 0, errors = errors)
}

#' Stop with a formatted error if the PIC-SURE configuration is invalid
#' @param config a project configuration list
#' @return the configuration, invisibly, if valid
#' @export
assert_valid_picsure_config <- function(config) {
  result <- validate_picsure_config(config)
  if (!result$valid) {
    stop(
      "Invalid PIC-SURE configuration:\n  - ", paste(result$errors, collapse = "\n  - "),
      call. = FALSE
    )
  }
  invisible(config)
}

#' PIC-SURE concept path of one mapped variable
#'
#' Expands the project's concept-path template for one dbGaP variable.
#'
#' @param config a project configuration list with a `picsure` block
#' @param variable_accession versioned or base phv accession, e.g.
#'   `"phv00204712.v3.p3"`
#' @param dataset_accession versioned or base pht accession, e.g.
#'   `"pht004063.v4.p3"`
#' @param variable_name the dbGaP VARNAME
#' @param dataset_name the dataset name (only used if the template asks for it)
#' @return a character scalar concept path, or `NA` if either accession is blank
#' @export
picsure_concept_path <- function(config, variable_accession, dataset_accession,
                                 variable_name, dataset_name = NA_character_) {
  phv <- extract_base_id(variable_accession)
  pht <- extract_base_id(dataset_accession)
  if (is.na(phv) || is.na(pht)) return(NA_character_)
  template <- config$picsure$concept_path_template %||% DEFAULT_PICSURE_CONCEPT_TEMPLATE
  values <- list(
    phs = study_template_values(config)$phs,
    pht_base = pht, phv_base = phv,
    VARNAME = trimws(variable_name), DATASET = dataset_name %||% ""
  )
  # glue would treat the template's backslashes as plain text, but expand by
  # hand to keep that guarantee independent of glue's escape handling
  out <- template
  for (nm in names(values)) out <- gsub(paste0("{", nm, "}"), values[[nm]], out, fixed = TRUE)
  out
}

#' Quote a string as R source, escaping backslashes and quotes
#'
#' Concept paths are full of backslashes, which [chr_literal()] (written for
#' accession-like tokens) does not escape.
#' @keywords internal
#' @noRd
r_string_literal <- function(x) {
  vapply(x, function(s) encodeString(s, quote = '"'), character(1), USE.NAMES = FALSE)
}
