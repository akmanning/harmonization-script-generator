#' Search the ingested variable catalog
#'
#' Matches `query` (case-insensitive) against variable name, phv accession,
#' description, dataset name, and coded-value labels via the precomputed
#' `search_text` field. Reused by both the Target editor and Mapping review
#' tabs (section 3 of the spec).
#'
#' @param query search string; blank/`NULL` returns all variables (subject to filters)
#' @param study_accession optional study accession to restrict to
#' @param dataset_accession optional dataset (pht) accession to restrict to
#' @param type_filter optional vector of `type` values to restrict to (e.g. `"string"`)
#' @param limit maximum rows to return, default 200
#' @param con optional open catalog connection; defaults to a fresh [open_catalog_db()]
#' @return data.frame of matching variables (one row per variable, `dataset_name` joined in).
#'   When more variables match than `limit` allows, only the first `limit` rows
#'   are returned, a [message()] reports the total, and the result carries
#'   attributes `truncated = TRUE`, `total` (all matches) and `limit`.
#' @export
search_variables <- function(query = NULL, study_accession = NULL, dataset_accession = NULL,
                              type_filter = NULL, limit = 200, con = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)

  sql <- "
    SELECT v.*, d.name AS dataset_name, d.description AS dataset_description
    FROM variables v
    JOIN datasets d ON d.accession = v.dataset_accession
    WHERE 1 = 1
  "
  params <- list()

  if (!is.null(query) && nzchar(trimws(query))) {
    sql <- paste0(sql, " AND (v.search_text LIKE ? OR v.phv_id LIKE ? OR v.phv_base LIKE ?)")
    like <- paste0("%", tolower(trimws(query)), "%")
    params <- c(params, list(like, like, like))
  }
  if (!is.null(study_accession)) {
    sql <- paste0(sql, " AND v.study_accession = ?")
    params <- c(params, list(study_accession))
  }
  if (!is.null(dataset_accession)) {
    sql <- paste0(sql, " AND v.dataset_accession = ?")
    params <- c(params, list(dataset_accession))
  }
  if (!is.null(type_filter) && length(type_filter) > 0) {
    placeholders <- paste(rep("?", length(type_filter)), collapse = ",")
    sql <- paste0(sql, " AND v.type IN (", placeholders, ")")
    params <- c(params, as.list(type_filter))
  }

  # fetch one extra row so we can tell whether the limit cut results off
  limit <- as.integer(limit)
  full_sql <- paste0(sql, " ORDER BY v.dataset_accession, v.var_name LIMIT ?;")
  res <- DBI::dbGetQuery(con, full_sql, params = c(params, list(limit + 1L)))

  if (nrow(res) > limit) {
    count_sql <- sub(
      "SELECT v\\.\\*, d\\.name AS dataset_name, d\\.description AS dataset_description",
      "SELECT COUNT(*) AS n",
      sql
    )
    total <- DBI::dbGetQuery(
      con, count_sql, params = if (length(params) > 0) params else NULL
    )$n
    res <- res[seq_len(limit), , drop = FALSE]
    attr(res, "truncated") <- TRUE
    attr(res, "total") <- total
    attr(res, "limit") <- limit
    message(sprintf(
      "search_variables(): %d variables match but only the first %d are returned; narrow the search or raise `limit`.",
      total, limit
    ))
  }
  res
}

#' Full detail for one variable, rendered from the var_report + data_dict
#'
#' @param phv_id the variable's catalog primary key (versioned + participant set)
#' @param con optional open catalog connection; defaults to a fresh [open_catalog_db()]
#' @return a list: `variable` (one-row data.frame), `dict_values`, `enums`
#'   (total group), `examples` (total group), `consent_stats` (all groups)
#' @export
get_variable_detail <- function(phv_id, con = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)

  variable <- DBI::dbGetQuery(
    con,
    "SELECT v.*, d.name AS dataset_name, d.description AS dataset_description,
            d.study_accession AS dataset_study_accession
     FROM variables v JOIN datasets d ON d.accession = v.dataset_accession
     WHERE v.phv_id = ?;",
    params = list(phv_id)
  )
  if (nrow(variable) == 0) {
    stop("No variable with phv_id: ", phv_id, call. = FALSE)
  }

  list(
    variable = variable,
    dict_values = DBI::dbGetQuery(con, "SELECT * FROM variable_dict_values WHERE phv_id = ?;", params = list(phv_id)),
    enums = DBI::dbGetQuery(con, "SELECT * FROM variable_enums WHERE phv_id = ? AND consent_group = 'total';", params = list(phv_id)),
    examples = DBI::dbGetQuery(con, "SELECT * FROM variable_examples WHERE phv_id = ? AND consent_group = 'total';", params = list(phv_id)),
    consent_stats = DBI::dbGetQuery(con, "SELECT * FROM variable_consent_stats WHERE phv_id = ?;", params = list(phv_id))
  )
}

#' List a study's datasets (for the search UI's dataset filter)
#'
#' @param study_accession optional study accession to restrict to
#' @param con optional open catalog connection; defaults to a fresh [open_catalog_db()]
#' @return data.frame with `accession` and `name`, ordered by name
#' @export
list_datasets <- function(study_accession = NULL, con = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (is.null(study_accession)) {
    DBI::dbGetQuery(con, "SELECT accession, name, description FROM datasets ORDER BY name;")
  } else {
    DBI::dbGetQuery(
      con, "SELECT accession, name, description FROM datasets WHERE study_accession = ? ORDER BY name;",
      params = list(study_accession)
    )
  }
}

#' Observed enum codes for a variable, looked up by base phv accession
#'
#' Rule proposals ([propose_rule()]) need the codes observed for a mapping
#' row's source variable; the mapping's `variable_accession` version may lag
#' the catalog's, so the lookup joins on the version-independent `phv_base`.
#'
#' @param phv_base base phv accession, e.g. `"phv00204871"` (a full versioned
#'   accession is accepted and reduced to its base)
#' @param con optional open catalog connection; defaults to a fresh [open_catalog_db()]
#' @return character vector of codes from the total consent group (may be empty)
#' @export
enum_codes_for_base <- function(phv_base, con = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- sub("\\..*$", "", trimws(phv_base))
  DBI::dbGetQuery(
    con,
    "SELECT e.code FROM variable_enums e
     JOIN variables v ON v.phv_id = e.phv_id
     WHERE v.phv_base = ? AND e.consent_group = 'total';",
    params = list(base)
  )$code
}

#' Distinct variable types present in the catalog (for the search type filter)
#' @param study_accession optional study accession to restrict to
#' @param con optional open catalog connection; defaults to a fresh [open_catalog_db()]
#' @return sorted character vector of non-null `type` values
#' @export
list_variable_types <- function(study_accession = NULL, con = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (is.null(study_accession)) {
    sort(DBI::dbGetQuery(con, "SELECT DISTINCT type FROM variables WHERE type IS NOT NULL;")$type)
  } else {
    sort(DBI::dbGetQuery(
      con, "SELECT DISTINCT type FROM variables WHERE type IS NOT NULL AND study_accession = ?;",
      params = list(study_accession)
    )$type)
  }
}
