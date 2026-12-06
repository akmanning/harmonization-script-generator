#' Plan the per-dataset PIC-SURE extraction for one exam (decision D16)
#'
#' The PIC-SURE counterpart of [extraction_plan()]: same dataset grouping,
#' rename map, and helper-name resolution (it reuses that planner), plus, per
#' dataset, the PIC-SURE concept path of every extracted variable (built from
#' the mapping row's phv/pht accessions and the project's concept-path
#' template). The dbGaP `SUBJECT_ID` merge-key rows have no PIC-SURE
#' equivalent and are not requested; datasets left with no variable are
#' dropped. The identifier columns of the output come from the optional
#' `picsure.subject_id_concept` / `picsure.dbgap_subject_id_concept`
#' concepts of the project configuration.
#'
#' @inheritParams extraction_plan
#' @return a list: `datasets` (per-dataset plans from [extraction_plan()] plus
#'   `concepts`, a character vector of concept paths named by VARNAME),
#'   `id_concepts` (named character vector: output column -> concept path;
#'   possibly empty), `has_subject_concept`, `dbgap_id_column` (or `NULL`),
#'   `output_columns`, and `findings`
#' @export
picsure_extraction_plan <- function(mapping, config, exam, rules = NULL) {
  assert_valid_picsure_config(config)
  base <- extraction_plan(mapping, config, exam, rules)
  # the linkage-file warning is about the dbGaP-file method
  findings <- base$findings[base$findings$check_id != "linkage_unconfigured", , drop = FALSE]

  st <- trimws(mapping$source_type)
  accession <- trimws(mapping$dataset_accession)
  varname <- trimws(mapping$variable_name)

  datasets <- list()
  for (d in base$datasets) {
    concepts <- character(0)
    for (vn in names(d$renames)) {
      if (identical(unname(d$renames[vn]), "Subject_ID")) next
      hit <- which(!is.na(accession) & accession == d$accession & !is.na(varname) & varname == vn &
                     !is.na(st) & st %in% c("dbgap_variable", "helper"))
      row <- mapping[hit[1], , drop = FALSE]
      path <- if (length(hit) > 0) {
        picsure_concept_path(config, row$variable_accession, d$accession, vn, d$name)
      } else NA_character_
      if (is.na(path)) {
        findings <- bind_findings(findings, new_finding(
          "picsure_concept_unresolved", "error", exam = exam, column = "variable_accession",
          message = sprintf(
            "dataset '%s' variable '%s': no variable_accession, so no PIC-SURE concept path can be built",
            d$label, vn
          )
        ))
        next
      }
      concepts[[vn]] <- path
    }
    if (length(concepts) == 0) {
      findings <- bind_findings(findings, new_finding(
        "picsure_dataset_skipped", "info", exam = exam, column = "dataset_accession",
        message = sprintf("dataset '%s' has only a merge key; nothing to request from PIC-SURE", d$label)
      ))
      next
    }
    d$concepts <- concepts
    datasets[[d$accession]] <- d
  }

  ps <- config$picsure
  non_blank <- function(x) if (is.null(x) || !nzchar(trimws(as.character(x)))) NULL else trimws(x)
  subject_concept <- non_blank(ps$subject_id_concept)
  dbgap_concept <- non_blank(ps$dbgap_subject_id_concept)
  dbgap_id_column <- config$linkage$dbgap_id_column %||% "dbGaP_Subject_ID"

  id_concepts <- character(0)
  if (!is.null(subject_concept)) id_concepts[["Subject_ID"]] <- subject_concept
  if (!is.null(dbgap_concept)) id_concepts[[dbgap_id_column]] <- dbgap_concept

  if (is.null(subject_concept)) {
    findings <- bind_findings(findings, new_finding(
      "picsure_subject_id_surrogate", "warning", exam = exam,
      message = paste(
        "no picsure.subject_id_concept configured: Subject_ID will be the PIC-SURE participant id,",
        "not the study's dbGaP SUBJECT_ID, so outputs will not join to dbGaP-file extractions"
      )
    ))
  }
  if (is.null(dbgap_concept) && !is.null(config$linkage)) {
    findings <- bind_findings(findings, new_finding(
      "picsure_dbgap_id_missing", "warning", exam = exam,
      message = sprintf(
        paste("no picsure.dbgap_subject_id_concept configured: the raw dataframe will have no '%s' column",
              "(the dbGaP linkage file is not read in PIC-SURE mode), and the cleaning script's expected-column check will fail"),
        dbgap_id_column
      )
    ))
  }

  output_columns <- unique(c(
    if (!is.null(dbgap_concept)) dbgap_id_column,
    "Subject_ID",
    unlist(lapply(datasets, function(d) unname(d$renames[names(d$concepts)])))
  ))

  list(
    datasets = datasets, id_concepts = id_concepts,
    has_subject_concept = !is.null(subject_concept),
    dbgap_id_column = if (!is.null(dbgap_concept)) dbgap_id_column else NULL,
    output_columns = output_columns, findings = findings
  )
}

#' Build the PIC-SURE extraction R Markdown script model for one exam (D16)
#'
#' The generated script obtains the mapped variables through the `picsure` R
#' adapter (one participant-level query per dataset), merges them, and writes
#' the same `raw_dataframe` CSV (same columns) the dbGaP-file extraction script
#' writes, so the cleaning script is shared. See [picsure_extraction_plan()].
#'
#' @inheritParams build_extraction_script_model
#' @return a list: `model` (a [script_model()]), `plan`, and `findings`
#' @export
build_picsure_extraction_script_model <- function(mapping, config, exam, rules = NULL,
                                                  raw_dd_file = NULL) {
  plan <- picsure_extraction_plan(mapping, config, exam, rules)
  findings <- plan$findings
  project <- config$project
  ps <- config$picsure
  raw_subdir <- config$paths$raw_data_subdir %||% "raw_data"
  raw_dd_file <- raw_dd_file %||% default_raw_dd_file(config, exam)

  params <- list(
    exam = as.character(exam),
    cohort = project$cohort_label,
    analyst = project$analyst,
    date_string = project$date_string,
    data_mode = "gsutil",
    output_root = config$paths$output_root %||% "",
    workdir = ".",
    functions_path = "functions.R",
    picsure_functions_path = "picsure_functions.R",
    raw_dd_file = raw_dd_file,
    picsure_platform = ps$platform,
    picsure_token_env = ps$token_env %||% DEFAULT_PICSURE_TOKEN_ENV,
    picsure_token_file = ps$token_file %||% "",
    drop_all_missing = TRUE
  )

  identifier_note <- if (plan$has_subject_concept) {
    sprintf("`Subject_ID` comes from the concept `%s`.", ps$subject_id_concept)
  } else {
    paste(
      "No `subject_id_concept` is configured, so `Subject_ID` is the PIC-SURE participant id,",
      "**not** the dbGaP `SUBJECT_ID` used in the study files."
    )
  }
  identifier_note <- paste(
    identifier_note,
    if (!is.null(plan$dbgap_id_column)) {
      sprintf("`%s` comes from the concept `%s`.", plan$dbgap_id_column, ps$dbgap_subject_id_concept)
    } else {
      "No `dbgap_subject_id_concept` is configured, so the raw dataframe has no dbGaP ID column."
    }
  )

  chunks <- list(
    chunk_md(render_template("picsure_extraction_intro.md.tmpl", list(
      cohort = project$cohort_label,
      exam = as.character(exam),
      study = project$study_accession,
      n_datasets = length(plan$datasets),
      identifier_note = identifier_note
    ))),
    chunk_r("setup", render_template("picsure_extraction_setup.R.tmpl"), options = "message=FALSE")
  )

  if (length(plan$id_concepts) > 0) {
    id_lines <- sprintf('  "%s" = %s', names(plan$id_concepts), r_string_literal(unname(plan$id_concepts)))
    chunks <- c(chunks, list(
      chunk_md("## Participant identifiers"),
      chunk_r("identifiers", render_template("picsure_identifiers.R.tmpl", list(
        id_concept_lines = paste(id_lines, collapse = ",\n")
      )))
    ))
  }

  for (d in plan$datasets) {
    finals <- unname(d$renames[names(d$concepts)])
    target_lines <- paste(sprintf("- `%s` -> `%s`", names(d$concepts), finals), collapse = "\n")
    concept_lines <- sprintf('  "%s" = %s', finals, r_string_literal(unname(d$concepts)))
    chunks <- c(chunks, list(
      chunk_md(sprintf("## %s\n\n%s", d$label, target_lines)),
      chunk_r(paste0("extract-", d$accession), render_template("picsure_dataset_acquisition.R.tmpl", list(
        dataset_label = d$label,
        object = d$object,
        concept_lines = paste(concept_lines, collapse = ",\n")
      )))
    ))
  }

  frame_list <- paste(
    vapply(plan$datasets, function(d) sprintf("  `%s` = %s", d$accession, d$object), character(1)),
    collapse = ",\n"
  )
  chunks <- c(chunks, list(
    chunk_md("## Combine all dataset frames"),
    chunk_r("merge-datasets", render_template("picsure_merge.R.tmpl", list(
      frame_list = frame_list,
      has_ids = length(plan$id_concepts) > 0,
      has_subject_concept = plan$has_subject_concept,
      dbgap_id_column = plan$dbgap_id_column %||% FALSE
    ))),
    chunk_md("## QC"),
    chunk_r("qc", render_template("picsure_extraction_qc.R.tmpl")),
    chunk_md("## Outputs"),
    chunk_r("outputs", render_template("extraction_outputs.R.tmpl", list(raw_subdir = raw_subdir))),
    chunk_r("session-info", "sessionInfo()")
  ))

  model <- script_model(
    kind = "extraction",
    title = sprintf("%s Exam %s PIC-SURE variable extraction (generated)", project$cohort_label, exam),
    params = params,
    chunks = chunks
  )
  list(model = model, plan = plan, findings = findings)
}
