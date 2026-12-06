# Shared fixtures for the PIC-SURE trait-source tests (decision D16).

#' Source the PIC-SURE runtime helpers (functions.R first, as the generated
#' scripts do) into a fresh environment
picsure_functions_env <- function() {
  env <- new.env(parent = globalenv())
  source(system.file("templates", "functions.R", package = "hsgen"), local = env)
  source(system.file("templates", "picsure_functions.R", package = "hsgen"), local = env)
  env
}

#' test_project_config() plus a PIC-SURE block (and optionally the ID concepts)
test_picsure_config <- function(ids = TRUE, method = "picsure", ...) {
  config <- test_project_config(...)
  config$trait_source <- list(method = method)
  config$picsure <- list(
    platform = "BDC_AUTHORIZED",
    token_env = "PICSURE_TOKEN_TEST",
    concept_path_template = DEFAULT_PICSURE_CONCEPT_TEMPLATE
  )
  if (ids) {
    config$picsure$subject_id_concept <- "\\_subject\\"
    config$picsure$dbgap_subject_id_concept <- "\\_dbgap\\"
  }
  config
}

#' A fake `picsure` namespace for the generated scripts to run against
#'
#' Mirrors the adapter surface the generated code uses: `Platform`,
#' `connect()`, `buildQuery(includeConcepts =)`, `runQuery(type =
#' "participant")` (a data frame with a "Patient ID" column plus one column per
#' requested concept path) and `searchDictionary()`. Participants overlap
#' partially across queries, and participant `n + 1` has no value in any
#' column (to exercise `drop_all_missing`). `calls` records connections and
#' queries; `omit` is a character vector of concept paths the "server" does
#' not know; `partial_ids` makes the identifier concepts miss a few participants.
mock_picsure_ns <- function(n = 40, calls = new.env(), omit = character(0), partial_ids = FALSE) {
  ns <- new.env()
  ns$Platform <- list(
    BDC_AUTHORIZED = list(name = "BDC_AUTHORIZED", requires_auth = TRUE),
    BDC_OPEN = list(name = "BDC_OPEN", requires_auth = FALSE)
  )
  ns$connect <- function(platform, token = "") {
    calls$connect <- list(platform = platform, token = token)
    structure(list(), class = "mock_picsure_session")
  }
  ns$buildQuery <- function(phenotypicFilter = NULL, includeConcepts = NULL, genomicFilters = NULL) {
    list(include = includeConcepts)
  }
  ns$runQuery <- function(session, query, type = "count", ...) {
    stopifnot(identical(type, "participant"))
    paths <- query$include
    calls$queries <- c(calls$queries, list(paths))
    # a different subject subset per query (keyed off the paths), plus the
    # all-missing participant
    seed <- sum(utf8ToInt(paste(paths, collapse = "")))
    ids <- c(setdiff(seq_len(n), which((seq_len(n) + seed) %% 7 == 0)), n + 1L)
    is_id_query <- all(basename(gsub("\\\\", "/", sub("\\\\$", "", paths))) %in% c("_subject", "_dbgap"))
    if (is_id_query) ids <- c(if (partial_ids) seq_len(n - 3L) else seq_len(n), n + 1L)
    df <- data.frame(`Patient ID` = ids, check.names = FALSE)
    real <- ids <= n
    for (p in setdiff(paths, omit)) {
      name <- basename(gsub("\\\\", "/", sub("\\\\$", "", p)))
      v <- switch(
        name,
        `_subject` = paste0("S", ids),
        `_dbgap` = paste0("D", ids),
        GENDER = rep(c("M", "F"), length.out = length(ids)),
        FAST0802 = rep(c("0", "1", "T"), length.out = length(ids)),
        round(20 + (ids * 7.3) %% 180, 1)
      )
      if (!(name %in% c("_subject", "_dbgap"))) v[!real] <- NA
      df[[p]] <- v
    }
    df
  }
  ns$searchDictionary <- function(session, term, ...) {
    data.frame(conceptPath = sprintf("\\suggested\\%s\\", term), name = term,
               stringsAsFactors = FALSE)
  }
  ns
}

#' Run `code` with the mock namespace installed and a fake token in the env
with_mock_picsure <- function(ns, code) {
  old_opt <- options(hsgen.picsure_ns = ns)
  old_tok <- Sys.getenv("PICSURE_TOKEN_TEST", unset = NA)
  Sys.setenv(PICSURE_TOKEN_TEST = "fake-token-for-tests")
  on.exit({
    options(old_opt)
    if (is.na(old_tok)) Sys.unsetenv("PICSURE_TOKEN_TEST") else Sys.setenv(PICSURE_TOKEN_TEST = old_tok)
  }, add = TRUE)
  force(code)
}
