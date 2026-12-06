#' Generate the per-exam extraction + cleaning scripts and companions (SPEC 3.7)
#'
#' For each requested exam this writes, into `out_dir`:
#' `{COHORT}_Exam{X}_extraction.Rmd`, `{COHORT}_Exam{X}_cleaning.Rmd`, the
#' generation-time raw data dictionary CSV (delivered by the extraction
#' script) and output data dictionary CSV (SPEC 5.4, delivered by the
#' cleaning script) - plus, once, the shared `functions.R` and a `README.md`
#' describing the run order and params.
#'
#' @param mapping_paths character vector of mapping CSV paths (one per exam;
#'   exam inferred from each filename as in [parse_mapping_csv()])
#' @param definition a harmonization definition list (see [read_definition()])
#' @param rules a rules list (see [read_rules()]); may be `NULL`
#' @param config a project configuration list (see [read_project_config()])
#' @param out_dir output directory (created if needed)
#' @param exams optional vector of exam identifiers to restrict generation to
#' @param con optional open catalog connection, used to enrich the raw data
#'   dictionary with catalog types/units; `NULL` skips the enrichment
#' @param trait_source how the extraction script obtains the trait data
#'   (decision D16): `"dbgap_files"` (consent-group phenotype files; writes
#'   `{COHORT}_Exam{X}_extraction.Rmd`) or `"picsure"` (the PIC-SURE API via
#'   the `picsure` R adapter; writes `{COHORT}_Exam{X}_extraction_picsure.Rmd`
#'   and a shared `picsure_functions.R`). `NULL` (default) uses the project
#'   configuration's `trait_source.method`. The cleaning script, data
#'   dictionaries and README are common to both.
#' @return invisibly, a list: `files` (character vector of everything
#'   written) and `findings` (combined generation findings data.frame)
#' @export
generate_scripts <- function(mapping_paths, definition, rules, config, out_dir,
                             exams = NULL, con = NULL, trait_source = NULL) {
  assert_valid_project_config(config)
  trait_source <- trait_source %||% trait_source_method(config)
  if (!(trait_source %in% TRAIT_SOURCE_METHODS)) {
    stop("trait_source must be one of ", paste0("'", TRAIT_SOURCE_METHODS, "'", collapse = ", "),
         " (got '", trait_source, "')", call. = FALSE)
  }
  use_picsure <- identical(trait_source, "picsure")
  if (use_picsure) assert_valid_picsure_config(config)
  if (definition_kind(definition) != "study") {
    stop("Generation needs a study-level definition; the active definition is the '",
         definition$harmonization$category_name,
         "' category - compose it into a study definition first (D11)", call. = FALSE)
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  cohort <- config$project$cohort_label
  files <- character(0)
  findings <- empty_findings()

  functions_dest <- file.path(out_dir, "functions.R")
  file.copy(template_path("functions.R"), functions_dest, overwrite = TRUE)
  files <- c(files, functions_dest)
  if (use_picsure) {
    picsure_functions_dest <- file.path(out_dir, "picsure_functions.R")
    file.copy(template_path("picsure_functions.R"), picsure_functions_dest, overwrite = TRUE)
    files <- c(files, picsure_functions_dest)
  }

  exam_labels <- character(0)
  for (path in mapping_paths) {
    parsed <- parse_mapping_csv(path)
    exam <- parsed$exam
    if (is.na(exam)) {
      findings <- bind_findings(findings, new_finding(
        "generation_exam_unknown", "error",
        message = sprintf("could not infer an exam number from '%s'; skipped", basename(path))
      ))
      next
    }
    if (!is.null(exams) && !(exam %in% exams)) next
    exam_labels <- c(exam_labels, as.character(exam))
    findings <- bind_findings(findings, parsed$findings)

    extraction <- if (use_picsure) {
      build_picsure_extraction_script_model(parsed$data, config, exam, rules)
    } else {
      build_extraction_script_model(parsed$data, config, exam, rules)
    }
    findings <- bind_findings(findings, extraction$findings)
    extraction_file <- file.path(out_dir, sprintf(
      "%s_Exam%s_extraction%s.Rmd", cohort, exam, if (use_picsure) "_picsure" else ""
    ))
    writeLines(render_script_model(extraction$model), extraction_file)

    cleaning <- build_cleaning_script_model(parsed$data, definition, rules, config, exam)
    findings <- bind_findings(findings, cleaning$findings)
    cleaning_file <- file.path(out_dir, sprintf("%s_Exam%s_cleaning.Rmd", cohort, exam))
    writeLines(render_script_model(cleaning$model), cleaning_file)

    raw_dd <- build_raw_data_dictionary(parsed$data, extraction$plan, con = con)
    raw_dd_file <- file.path(out_dir, default_raw_dd_file(config, exam))
    utils::write.csv(raw_dd, raw_dd_file, row.names = FALSE)

    output_dd <- build_output_data_dictionary(definition, parsed$data, rules, exam)
    output_dd_file <- file.path(out_dir, default_output_dd_file(config, exam))
    utils::write.csv(output_dd, output_dd_file, row.names = FALSE)

    files <- c(files, extraction_file, cleaning_file, raw_dd_file, output_dd_file)
  }

  readme_file <- file.path(out_dir, "README.md")
  writeLines(render_template("README.md.tmpl", list(
    cohort = cohort,
    study = config$project$study_accession,
    definition_name = definition$harmonization$name,
    definition_version = as.character(definition$harmonization$version),
    analyst = config$project$analyst,
    date_string = config$project$date_string,
    exams = paste(sort(unique(exam_labels)), collapse = ", "),
    attendance_mode = config$attendance$mode %||% "keep_all",
    generated_on = format(Sys.Date()),
    picsure = use_picsure,
    dbgap_files = !use_picsure,
    picsure_platform = config$picsure$platform %||% "",
    picsure_token_env = config$picsure$token_env %||% DEFAULT_PICSURE_TOKEN_ENV
  )), readme_file)
  files <- c(files, readme_file)

  invisible(list(files = files, findings = findings))
}

#' Build the raw (extraction-stage) data dictionary for one exam
#'
#' The generated companion of the extraction Rmd's raw dataframe: one row per
#' extracted dbGaP column, with its dataset, accessions, description, the
#' output column name it is renamed to, and - when a catalog connection is
#' supplied - the catalog's type and units. Written at generation time (the
#' app is metadata-only and already holds the catalog); the extraction script
#' just delivers it next to the raw data.
#'
#' @param mapping a mapping data.frame (the `data` element of [parse_mapping_csv()])
#' @param plan an [extraction_plan()] result for the same mapping/exam
#' @param con optional open catalog connection
#' @return a data.frame, one row per extracted column
#' @export
build_raw_data_dictionary <- function(mapping, plan, con = NULL) {
  rows <- list()
  # PIC-SURE plans (D16) carry per-variable concept paths; the dictionary then
  # records them in a trailing CONCEPT_PATH column
  has_concepts <- any(vapply(plan$datasets, function(d) !is.null(d$concepts), logical(1)))
  for (d in plan$datasets) {
    for (k in seq_along(d$renames)) {
      varname <- names(d$renames)[k]
      map_hit <- which(
        !is.na(mapping$dataset_accession) & trimws(mapping$dataset_accession) == d$accession &
          !is.na(mapping$variable_name) & trimws(mapping$variable_name) == varname
      )
      map_row <- if (length(map_hit) > 0) mapping[map_hit[1], , drop = FALSE] else NULL
      rows[[length(rows) + 1]] <- data.frame(
        dataset_accession = d$accession,
        dataset_name = d$name,
        variable_accession = if (!is.null(map_row)) na_to_blank(map_row$variable_accession) else "",
        VARNAME = varname,
        VARDESC = if (!is.null(map_row)) na_to_blank(map_row$variable_description) else "",
        TYPE = "",
        UNITS = "",
        VARNAMEFINAL = unname(d$renames[k]),
        stringsAsFactors = FALSE
      )
      if (has_concepts) {
        rows[[length(rows)]]$CONCEPT_PATH <- if (varname %in% names(d$concepts)) d$concepts[[varname]] else ""
      }
    }
  }
  for (k in seq_along(plan$id_concepts)) {
    rows[[length(rows) + 1]] <- data.frame(
      dataset_accession = "", dataset_name = "PIC-SURE identifier concepts",
      variable_accession = "",
      VARNAME = basename(gsub("\\\\", "/", sub("\\\\$", "", plan$id_concepts[[k]]))),
      VARDESC = "", TYPE = "", UNITS = "", VARNAMEFINAL = names(plan$id_concepts)[k],
      CONCEPT_PATH = unname(plan$id_concepts[k]),
      stringsAsFactors = FALSE
    )
  }
  dd <- do.call(rbind, rows)

  if (!is.null(con) && !is.null(dd) && nrow(dd) > 0) {
    bases <- extract_base_id(dd$variable_accession)
    lookup_bases <- unique(bases[!is.na(bases)])
    if (length(lookup_bases) > 0) {
      placeholders <- paste(rep("?", length(lookup_bases)), collapse = ",")
      cat_rows <- DBI::dbGetQuery(
        con,
        sprintf("SELECT phv_base, type, units FROM variables WHERE phv_base IN (%s)", placeholders),
        params = as.list(lookup_bases)
      )
      idx <- match(bases, cat_rows$phv_base)
      dd$TYPE <- ifelse(is.na(idx), "", ifelse(is.na(cat_rows$type[idx]), "", cat_rows$type[idx]))
      dd$UNITS <- ifelse(is.na(idx), "", ifelse(is.na(cat_rows$units[idx]), "", cat_rows$units[idx]))
    }
  }
  dd
}
