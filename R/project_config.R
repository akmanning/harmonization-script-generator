#' Default dbGaP consent-group file path template (SPEC section 2.4)
#'
#' Placeholders: `{phs}` (e.g. `phs000280`), `{v}`, `{p}`, `{cN}` (consent
#' suffix, e.g. `c1`), `{pht}` (versioned dataset accession without the
#' participant set, e.g. `pht012813.v2`), `{DATASET}` (dataset name),
#' `{CONSENT_TAG}` (e.g. `HMB-IRB`). Matches the observed ARIC layout; other
#' cohorts override it per project.
#' @export
DEFAULT_DBGAP_FILE_TEMPLATE <-
  "{phs}.{v}.{p}.{cN}/{phs}.{v}.{pht}.{p}.{cN}.{DATASET}.{CONSENT_TAG}.txt.gz"

#' Default Subject-ID linkage file name template (SPEC section 2.4)
#'
#' Same placeholders as [DEFAULT_DBGAP_FILE_TEMPLATE], minus the consent-group
#' tokens: the linkage dataset is a MULTI file (all consent groups combined)
#' that dbGaP stores under the c1 folder. Matches the observed ARIC layout,
#' e.g. `phs000280.v9.p3.c1/phs000280.v9.pht001440.v7.p3.ARIC_Subject.MULTI.txt.gz`;
#' other cohorts override it per project.
#' @export
DEFAULT_LINKAGE_FILE_TEMPLATE <-
  "{phs}.{v}.{p}.c1/{phs}.{v}.{pht}.{p}.{DATASET}.MULTI.txt.gz"

#' Read a project configuration YAML (SPEC section 2.4)
#'
#' @param path path to a project `config.yaml`
#' @param validate if `TRUE` (default), calls [assert_valid_project_config()]
#' @return the configuration as a nested list
#' @export
read_project_config <- function(path, validate = TRUE) {
  config <- yaml::read_yaml(path)
  if (validate) assert_valid_project_config(config)
  config
}

#' Validate a project configuration's structure (SPEC section 2.4)
#'
#' @param config a project configuration list (see [read_project_config()])
#' @return a list: `valid` (logical) and `errors` (character vector)
#' @export
validate_project_config <- function(config) {
  errors <- character(0)
  p <- config$project
  if (is.null(p)) {
    errors <- c(errors, "project: missing required top-level 'project' block")
  } else {
    for (field in c("cohort_label", "study_accession", "analyst", "date_string")) {
      if (is.null(p[[field]]) || !nzchar(trimws(as.character(p[[field]])))) {
        errors <- c(errors, sprintf("project.%s: required", field))
      }
    }
    if (!is.null(p$study_accession)) {
      parsed <- tryCatch(parse_phs_accession(p$study_accession), error = function(e) NULL)
      if (is.null(parsed) || is.na(parsed$v) || is.na(parsed$p)) {
        errors <- c(errors, sprintf(
          "project.study_accession: must be a full phs accession like 'phs000280.v9.p3' (got '%s')",
          p$study_accession
        ))
      }
    }
  }

  cg <- config$consent_groups
  if (is.null(cg) || length(cg) == 0) {
    errors <- c(errors, "consent_groups: must be a non-empty list of {suffix, tag} pairs")
  } else {
    for (i in seq_along(cg)) {
      if (is.null(cg[[i]]$suffix) || is.null(cg[[i]]$tag)) {
        errors <- c(errors, sprintf("consent_groups[%d]: requires both 'suffix' and 'tag'", i))
      }
    }
  }

  lk <- config$linkage
  if (!is.null(lk)) {
    for (field in c("dataset_accession", "dataset_name", "file_template",
                    "subject_id_column", "dbgap_id_column")) {
      if (is.null(lk[[field]]) || !nzchar(trimws(as.character(lk[[field]])))) {
        errors <- c(errors, sprintf("linkage.%s: required when a 'linkage' block is present", field))
      }
    }
  }

  att <- config$attendance
  if (!is.null(att$mode) && !(att$mode %in% c("keep_all", "filter"))) {
    errors <- c(errors, sprintf(
      "attendance.mode: must be 'keep_all' or 'filter' (got '%s')", att$mode
    ))
  }

  method <- trait_source_method(config)
  if (!(method %in% TRAIT_SOURCE_METHODS)) {
    errors <- c(errors, sprintf(
      "trait_source.method: must be one of %s (got '%s')",
      paste0("'", TRAIT_SOURCE_METHODS, "'", collapse = ", "), method
    ))
  } else if (identical(method, "picsure")) {
    errors <- c(errors, validate_picsure_config(config)$errors)
  }

  list(valid = length(errors) == 0, errors = errors)
}

#' Stop with a formatted error if a project configuration fails validation
#' @param config a project configuration list
#' @return the configuration, invisibly, if valid
#' @export
assert_valid_project_config <- function(config) {
  result <- validate_project_config(config)
  if (!result$valid) {
    stop(
      "Invalid project configuration:\n  - ", paste(result$errors, collapse = "\n  - "),
      call. = FALSE
    )
  }
  invisible(config)
}

#' The versioned dataset token for path templates (`pht012813.v2.p3` -> `pht012813.v2`)
#' @keywords internal
#' @noRd
pht_template_token <- function(dataset_accession) {
  sub("\\.p\\d+$", "", trimws(dataset_accession))
}

#' Template values common to every file path of a study
#' @keywords internal
#' @noRd
study_template_values <- function(config) {
  parsed <- parse_phs_accession(config$project$study_accession)
  list(phs = parsed$phs, v = parsed$v, p = parsed$p)
}

#' Relative path of one dataset's consent-group file (SPEC section 2.4)
#'
#' Expands the project's dbGaP file path template for one dataset and one
#' consent group. The result is relative to the project's dbGaP root (bucket
#' or local directory), so the same relpath works in both `data_mode`s.
#'
#' @param config a project configuration list
#' @param dataset_accession versioned dataset accession, e.g. `"pht012813.v2.p3"`
#' @param dataset_name dataset name, e.g. `"DERIVE48"`
#' @param consent_group one element of `config$consent_groups` (list with `suffix`, `tag`)
#' @return character scalar relative path
#' @export
dbgap_file_relpath <- function(config, dataset_accession, dataset_name, consent_group) {
  template <- config$paths$dbgap_file_template %||% DEFAULT_DBGAP_FILE_TEMPLATE
  values <- c(study_template_values(config), list(
    cN = consent_group$suffix,
    CONSENT_TAG = consent_group$tag,
    pht = pht_template_token(dataset_accession),
    DATASET = dataset_name
  ))
  as.character(expand_path_template(template, values))
}

#' Relative path of the project's Subject-ID linkage file
#'
#' @param config a project configuration list with a `linkage` block
#' @return character scalar relative path, or `NULL` if no linkage is configured
#' @export
linkage_file_relpath <- function(config) {
  lk <- config$linkage
  if (is.null(lk)) return(NULL)
  values <- c(study_template_values(config), list(
    pht = pht_template_token(lk$dataset_accession),
    DATASET = lk$dataset_name
  ))
  as.character(expand_path_template(lk$file_template, values))
}

#' Parse consent-group form text into the config's `{suffix, tag}` list
#'
#' The Project setup form accepts one `suffix = tag` pair per line, e.g.
#' `c1 = HMB-IRB`.
#'
#' @param text the textarea contents
#' @return a list of `list(suffix, tag)` entries
#' @export
parse_consent_groups_text <- function(text) {
  if (is.null(text) || !nzchar(trimws(text %||% ""))) return(list())
  lines <- trimws(strsplit(text, "\r?\n")[[1]])
  lines <- lines[nzchar(lines)]
  matches <- regmatches(lines, regexec("^([^=]+?)\\s*=\\s*(.+)$", lines))
  bad <- lines[vapply(matches, length, integer(1)) != 3]
  if (length(bad) > 0) {
    stop("Consent-group lines must look like 'c1 = HMB-IRB'; could not parse: ",
         paste(bad, collapse = "; "), call. = FALSE)
  }
  lapply(matches, function(m) list(suffix = m[2], tag = m[3]))
}

#' Format the config's consent groups back into form text
#' @param consent_groups a list of `list(suffix, tag)` entries
#' @return one `suffix = tag` line per group
#' @export
format_consent_groups_text <- function(consent_groups) {
  if (is.null(consent_groups) || length(consent_groups) == 0) return("")
  paste(vapply(consent_groups, function(g) paste0(g$suffix, " = ", g$tag), character(1)),
        collapse = "\n")
}

#' Assemble a project configuration from Project-setup form values
#'
#' Builds the nested config list (SPEC section 2.4) and validates it with
#' [assert_valid_project_config()] so an invalid form can never become the
#' active configuration.
#'
#' @param project named list: `cohort_label`, `phase_label`,
#'   `study_accession`, `analyst`, `date_string`
#' @param consent_groups a list of `list(suffix, tag)` entries
#'   (e.g. from [parse_consent_groups_text()])
#' @param paths named list: `dbgap_root`, `output_root`, `raw_data_subdir`,
#'   `transformed_data_subdir`, `dbgap_file_template`
#' @param linkage optional named list (see [validate_project_config()]);
#'   `NULL` or an all-blank list omits the block
#' @param attendance named list: `mode` (`"keep_all"`/`"filter"`) and
#'   optional `variable`
#' @param trait_source optional named list with `method`
#'   (`"dbgap_files"`/`"picsure"`, decision D16); `NULL` omits the block
#'   (equivalent to `"dbgap_files"`)
#' @param picsure optional PIC-SURE settings list (see
#'   [validate_picsure_config()]); blank values are dropped, and the whole
#'   block is omitted when `NULL`
#' @return a validated project configuration list
#' @export
assemble_project_config <- function(project, consent_groups, paths,
                                    linkage = NULL, attendance = list(mode = "keep_all"),
                                    trait_source = NULL, picsure = NULL) {
  if (!is.null(picsure)) {
    picsure <- Filter(function(x) !is.null(x) && nzchar(trimws(as.character(x))), picsure)
    if (length(picsure) == 0) picsure <- NULL
  }
  if (!is.null(linkage) && all(vapply(linkage, function(x) is.null(x) || !nzchar(trimws(as.character(x %||% ""))), logical(1)))) {
    linkage <- NULL
  }
  config <- compact(list(
    project = project,
    consent_groups = consent_groups,
    paths = paths,
    linkage = linkage,
    attendance = attendance,
    trait_source = trait_source,
    picsure = picsure
  ))
  assert_valid_project_config(config)
  config
}

#' Write a project configuration YAML (SPEC section 2.4)
#' @param config a project configuration list
#' @param path destination `.yaml` file path
#' @param validate if `TRUE` (default), calls [assert_valid_project_config()] first
#' @return `path`, invisibly
#' @export
write_project_config <- function(config, path, validate = TRUE) {
  if (validate) assert_valid_project_config(config)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(config, path)
  invisible(path)
}
