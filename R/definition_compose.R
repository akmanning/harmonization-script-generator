#' The core category every study composition must include (decision D15)
#'
#' The merge-key/linkage machinery is identical for every study, and its
#' variables (`Cohort`, `Cohort_Phase`, `dbGaP_Subject_ID`, `Subject_ID`,
#' `Cohort_ID`) must always appear in the output files, so
#' [compose_definitions()] prepends this category implicitly when it is not
#' among the inputs.
#' @export
CORE_CATEGORY_NAME <- "dbGAP_variables"

#' Is a definition the core (always-included) category? (D15)
#'
#' @param def a harmonization definition list
#' @return `TRUE` for the core `dbGAP_variables` category definition
#' @export
is_core_category <- function(def) {
  identical(def$harmonization$category_name, CORE_CATEGORY_NAME)
}

#' Path to the bundled core category definition file
#' @keywords internal
#' @noRd
core_category_path <- function() {
  path <- system.file(
    "harmonizations", "categories",
    sprintf("variable_category_%s.yaml", CORE_CATEGORY_NAME),
    package = "hsgen"
  )
  if (!nzchar(path)) {
    stop("Bundled core category file 'variable_category_", CORE_CATEGORY_NAME,
         ".yaml' not found in the package library", call. = FALSE)
  }
  path
}

#' Compose category definitions into one study definition
#'
#' Concatenates the variables of several category-level definitions into a
#' single study-level definition (SPEC milestone 8):
#'
#' * each variable is stamped with a `category` field from its source's
#'   `category_name` (D9);
#' * `harmonization.sources` records the provenance of every input as
#'   `{file, category_name, version}` entries (D10);
#' * two categories defining the same variable name is an error, as is any
#'   disagreement in `missing_codes` / `visit_placeholder` across inputs;
#'   blanking rules are concatenated and their `{group: <tag>}` references
#'   resolve against the union of tags after merge (D13);
#' * the core `dbGAP_variables` category is implicitly prepended, resolved
#'   from the bundled library, when it is not among the inputs (D15).
#'
#' @param defs a list of category-level definitions; each element is either
#'   a definition list (as from [read_definition()]) or a path to a category
#'   YAML file. For path inputs the `sources` entry records the file's
#'   basename; for list inputs it records the conventional
#'   `variable_category_<category_name>.yaml` name (D9).
#' @param name,version study harmonization name/version for the result
#' @param date,contacts,label,output_file_pattern remaining study-level
#'   header fields; `contacts` defaults to the union of the inputs' contacts,
#'   `label` to `name`, and `output_file_pattern` to the study-level default
#'   `"{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}"` (D11)
#' @return a validated study-level harmonization definition
#' @export
compose_definitions <- function(defs, name, version, date = NULL, contacts = NULL,
                                label = NULL,
                                output_file_pattern = "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}") {
  if (!is.list(defs) || length(defs) == 0) {
    stop("'defs' must be a non-empty list of category definitions (or paths to them)", call. = FALSE)
  }

  inputs <- lapply(defs, function(d) {
    if (is.character(d) && length(d) == 1) {
      list(def = read_definition(d), file = basename(d))
    } else {
      assert_valid_definition(d)
      list(def = d, file = sprintf("variable_category_%s.yaml", d$harmonization$category_name))
    }
  })

  for (input in inputs) {
    if (definition_kind(input$def) != "category") {
      stop("compose_definitions() takes category-level definitions only; '",
           input$def$harmonization$name, "' is a study-level definition", call. = FALSE)
    }
  }

  # D15: the core category is always part of a study composition.
  if (!any(vapply(inputs, function(x) is_core_category(x$def), logical(1)))) {
    core_path <- core_category_path()
    inputs <- c(list(list(def = read_definition(core_path), file = basename(core_path))), inputs)
  }

  category_names <- vapply(inputs, function(x) x$def$harmonization$category_name, character(1))
  if (anyDuplicated(category_names)) {
    stop("Duplicate category input(s): ",
         paste(unique(category_names[duplicated(category_names)]), collapse = ", "), call. = FALSE)
  }

  # D13: header fields that shape every variable must agree across inputs.
  for (field in c("missing_codes", "visit_placeholder")) {
    values <- lapply(inputs, function(x) x$def$harmonization[[field]])
    agrees <- vapply(values, function(v) identical(v, values[[1]]), logical(1))
    if (!all(agrees)) {
      stop("Cannot compose: '", field, "' differs between categories ",
           category_names[1], " and ",
           paste(category_names[!agrees], collapse = ", "), call. = FALSE)
    }
  }

  # D13: same variable name in two categories is an error, never last-wins.
  owner <- list()
  collisions <- character(0)
  for (input in inputs) {
    cat_name <- input$def$harmonization$category_name
    for (v in input$def$variables) {
      if (!is.null(owner[[v$name]])) {
        collisions <- c(collisions, sprintf(
          "'%s' (in %s and %s)", v$name, owner[[v$name]], cat_name
        ))
      } else {
        owner[[v$name]] <- cat_name
      }
    }
  }
  if (length(collisions) > 0) {
    stop("Cannot compose: variable name(s) defined in more than one category: ",
         paste(collisions, collapse = "; "), call. = FALSE)
  }

  variables <- unlist(lapply(inputs, function(input) {
    lapply(input$def$variables, function(v) {
      v$category <- input$def$harmonization$category_name
      v
    })
  }), recursive = FALSE)

  blanking_rules <- unlist(lapply(inputs, function(x) x$def$blanking_rules), recursive = FALSE)

  sources <- lapply(inputs, function(input) {
    list(
      file = input$file,
      category_name = input$def$harmonization$category_name,
      version = input$def$harmonization$version
    )
  })

  if (is.null(contacts)) {
    contacts <- unique(unlist(lapply(inputs, function(x) x$def$harmonization$contacts)))
  }

  def <- list(
    harmonization = compact(list(
      name = name,
      version = as.character(version),
      date = date,
      contacts = contacts,
      label = label %||% name,
      output_file_pattern = output_file_pattern,
      visit_placeholder = inputs[[1]]$def$harmonization$visit_placeholder,
      missing_codes = inputs[[1]]$def$harmonization$missing_codes,
      sources = sources
    )),
    variables = variables
  )
  if (length(blanking_rules) > 0) def$blanking_rules <- blanking_rules

  assert_valid_definition(def)
  def
}

#' Ordered unique categories present in a definition
#'
#' @param def a harmonization definition list
#' @return a character vector: for a category-level definition its own
#'   `category_name`; for a study-level definition the categories of its
#'   variables in first-appearance order (uncategorized variables contribute
#'   nothing)
#' @export
definition_categories <- function(def) {
  if (definition_kind(def) == "category") return(def$harmonization$category_name)
  unique(unlist(lapply(def$variables, function(v) v$category)))
}

#' Split a study definition back into per-category definitions
#'
#' The inverse of [compose_definitions()]: groups the study definition's
#' variables by their `category` stamp and rebuilds one category-level
#' definition per category, so a single category can be edited and saved
#' back to the library. Header `version` comes from the study's matching
#' `sources` entry when present (falling back to the study version);
#' category `label`s are not recorded in `sources` and so are not restored.
#' Each blanking rule travels to the single category holding the variables
#' its `set_na` targets resolve to.
#'
#' @param def a study-level definition whose variables all carry `category`
#' @return a named list of category-level definitions, one per category, in
#'   first-appearance order
#' @export
decompose_definition <- function(def) {
  if (definition_kind(def) != "study") {
    stop("decompose_definition() takes a study-level definition", call. = FALSE)
  }
  uncategorized <- vapply(def$variables, function(v) is.null(v$category), logical(1))
  if (any(uncategorized)) {
    stop("Cannot decompose: variable(s) without a 'category' field: ",
         paste(vapply(def$variables[uncategorized], function(v) v$name, character(1)), collapse = ", "),
         call. = FALSE)
  }

  categories <- definition_categories(def)
  h <- def$harmonization

  source_version <- function(cat_name) {
    for (s in h$sources) {
      if (identical(s$category_name, cat_name)) return(s$version)
    }
    h$version
  }

  variable_category <- vapply(def$variables, function(v) v$category, character(1))
  variable_names <- vapply(def$variables, function(v) v$name, character(1))
  tag_owner <- function(tag) {
    holds <- vapply(def$variables, function(v) tag %in% v$tags, logical(1))
    unique(variable_category[holds])
  }

  # Route each blanking rule to the one category holding all its targets.
  rules_by_category <- stats::setNames(vector("list", length(categories)), categories)
  for (i in seq_along(def$blanking_rules)) {
    rule <- def$blanking_rules[[i]]
    target_cats <- unique(unlist(lapply(rule$set_na, function(target) {
      if (is.list(target)) tag_owner(target$group) else variable_category[variable_names == target]
    })))
    if (length(target_cats) != 1) {
      stop("Cannot decompose: blanking_rules[", i, "] targets span categories: ",
           paste(target_cats, collapse = ", "), call. = FALSE)
    }
    rules_by_category[[target_cats]] <- c(rules_by_category[[target_cats]], list(rule))
  }

  result <- lapply(categories, function(cat_name) {
    variables <- lapply(def$variables[variable_category == cat_name], function(v) {
      v$category <- NULL
      v
    })
    out <- list(
      harmonization = compact(list(
        category_name = cat_name,
        version = source_version(cat_name),
        date = h$date,
        contacts = h$contacts,
        visit_placeholder = h$visit_placeholder,
        missing_codes = h$missing_codes
      )),
      variables = variables
    )
    if (!is.null(rules_by_category[[cat_name]])) {
      out$blanking_rules <- rules_by_category[[cat_name]]
    }
    assert_valid_definition(out)
    out
  })
  stats::setNames(result, categories)
}
