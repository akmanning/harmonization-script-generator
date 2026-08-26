#' Allowed `final_data_type` / variable `type` vocabulary (SPEC section 2.1)
#' @export
DEFINITION_VARIABLE_TYPES <- c("categorical", "continuous", "character", "string")

#' Rule library vocabulary (SPEC section 5.3)
#'
#' The only valid values for a variable's `derivation$rule`. Rule types are
#' generic and parameterized; a new harmonization definition must reuse this
#' list rather than inventing ad hoc rule names.
#' @export
DEFINITION_RULE_TYPES <- c(
  "map_values", "recode_sex", "unit_convert", "any_of", "case_when_generic",
  "flag_with_exclusion_list", "conditional_value", "threshold_flag",
  "prior_exam_composite", "constant", "not_available_fill"
)

#' Kind of a harmonization definition: study-level or category-level
#'
#' Kind is inferred from which identity key the `harmonization` header
#' carries (decision D8): `harmonization.name` marks a study definition,
#' `harmonization.category_name` marks a category definition. Exactly one of
#' the two must be present; there is no separate `kind:` field.
#'
#' @param def a harmonization definition list
#' @return `"study"` or `"category"`
#' @export
definition_kind <- function(def) {
  h <- def$harmonization
  has_name <- !is_blank(h$name)
  has_category <- !is_blank(h$category_name)
  if (has_name && !has_category) return("study")
  if (has_category && !has_name) return("category")
  stop(
    "Cannot determine definition kind: exactly one of harmonization.name (study) ",
    "or harmonization.category_name (category) must be set",
    call. = FALSE
  )
}

#' Validate a harmonization definition (SPEC section 2.3)
#'
#' A harmonization definition is a plain nested list with the shape produced
#' by [read_definition()] / [yaml::read_yaml()]: a `harmonization` metadata
#' block, an ordered `variables` list, and an optional `blanking_rules` list.
#' This checks the format itself (JSON-schema-style), not any particular
#' trait list - the checks are the same regardless of which harmonization
#' definition is passed in.
#'
#' A definition is either study-level (`harmonization.name`) or
#' category-level (`harmonization.category_name`) - see [definition_kind()].
#' Category definitions may not set `output_file_pattern` or `sources`
#' (decisions D10/D11); those are study-level fields.
#'
#' @param def a harmonization definition list
#' @return a list: `valid` (logical) and `errors` (character vector, one
#'   formatted, located message per problem; empty if valid)
#' @export
validate_definition <- function(def) {
  errors <- character(0)

  h <- def$harmonization
  kind <- NULL
  if (is.null(h)) {
    errors <- c(errors, "harmonization: missing required top-level 'harmonization' block")
  } else {
    has_name <- !is_blank(h$name)
    has_category <- !is_blank(h$category_name)
    if (!has_name && !has_category) {
      errors <- c(errors, "harmonization.name: required (or harmonization.category_name for a category-level definition)")
    } else if (has_name && has_category) {
      errors <- c(errors, "harmonization: 'name' and 'category_name' are mutually exclusive (a definition is either study- or category-level)")
    } else {
      kind <- if (has_category) "category" else "study"
    }
    if (is_blank(h$version)) errors <- c(errors, "harmonization.version: required")

    if (identical(kind, "category")) {
      if (!is.null(h$output_file_pattern)) {
        errors <- c(errors, "harmonization.output_file_pattern: not allowed on a category-level definition (study-level only)")
      }
      if (!is.null(h$sources)) {
        errors <- c(errors, "harmonization.sources: not allowed on a category-level definition (study-level only)")
      }
    }
    if (!is.null(h$sources) && !identical(kind, "category")) {
      if (!is.list(h$sources)) {
        errors <- c(errors, "harmonization.sources: must be a list of {file, category_name, version} entries")
      } else {
        for (i in seq_along(h$sources)) {
          s <- h$sources[[i]]
          if (!is.list(s) || is_blank(s$category_name)) {
            errors <- c(errors, sprintf(
              "harmonization.sources[%d]: each entry must be a map with at least 'category_name'", i
            ))
          }
        }
      }
    }
  }

  vars <- def$variables
  if (is.null(vars) || length(vars) == 0) {
    errors <- c(errors, "variables: must be a non-empty list")
    vars <- list()
  }

  names_seen <- character(0)
  for (i in seq_along(vars)) {
    v <- vars[[i]]
    loc <- variable_location(i, v)

    if (is_blank(v$name)) {
      errors <- c(errors, sprintf("%s: missing required field 'name'", loc))
    } else if (v$name %in% names_seen) {
      errors <- c(errors, sprintf("%s: duplicate variable name '%s'", loc, v$name))
    } else {
      names_seen <- c(names_seen, v$name)
    }

    if (is_blank(v$type) || !(v$type %in% DEFINITION_VARIABLE_TYPES)) {
      errors <- c(errors, sprintf(
        "%s: invalid type '%s' (must be one of: %s)",
        loc, one_line(v$type), paste(DEFINITION_VARIABLE_TYPES, collapse = ", ")
      ))
    }

    if (!is.null(v$derivation)) {
      rule <- v$derivation$rule
      if (is_blank(rule) || !(rule %in% DEFINITION_RULE_TYPES)) {
        errors <- c(errors, sprintf(
          "%s: unknown derivation rule '%s' (must be one of: %s)",
          loc, one_line(rule), paste(DEFINITION_RULE_TYPES, collapse = ", ")
        ))
      }
    }

    if (!is.null(v$tags) && !is_string_list(v$tags)) {
      errors <- c(errors, sprintf("%s: 'tags' must be a list of strings", loc))
    }

    if (!is.null(v$category)) {
      if (!(is.character(v$category) && length(v$category) == 1 && nzchar(trimws(v$category)))) {
        errors <- c(errors, sprintf("%s: 'category' must be a single non-empty string", loc))
      } else if (identical(kind, "category") && !identical(v$category, h$category_name)) {
        errors <- c(errors, sprintf(
          "%s: 'category' is '%s' but this category-level definition is '%s'",
          loc, v$category, h$category_name
        ))
      }
    }
  }

  tag_index <- unique(unlist(lapply(vars, function(v) v$tags)))
  br <- def$blanking_rules
  for (i in seq_along(br)) {
    rule <- br[[i]]
    loc <- sprintf("blanking_rules[%d]", i)

    if (is_blank(rule$when)) {
      errors <- c(errors, sprintf("%s: missing required field 'when'", loc))
    }
    if (is.null(rule$set_na) || length(rule$set_na) == 0) {
      errors <- c(errors, sprintf("%s: missing required field 'set_na'", loc))
      next
    }
    for (j in seq_along(rule$set_na)) {
      target <- rule$set_na[[j]]
      target_loc <- sprintf("%s.set_na[%d]", loc, j)
      if (is.list(target) && !is.null(target$group)) {
        if (!(target$group %in% tag_index)) {
          errors <- c(errors, sprintf(
            "%s: unknown rule reference - no variable is tagged '%s'", target_loc, target$group
          ))
        }
      } else if (is.character(target)) {
        if (!(target %in% names_seen)) {
          errors <- c(errors, sprintf(
            "%s: unknown rule reference - no variable named '%s'", target_loc, target
          ))
        }
      } else {
        errors <- c(errors, sprintf(
          "%s: must be either {group: <tag>} or a variable name string", target_loc
        ))
      }
    }
  }

  list(valid = length(errors) == 0, errors = errors)
}

is_blank <- function(x) {
  if (is.null(x) || length(x) != 1) return(is.null(x))
  if (is.na(x)) return(TRUE)
  is.character(x) && !nzchar(trimws(x))
}

one_line <- function(x) {
  if (is.null(x)) return("NULL")
  if (length(x) != 1) return(paste(x, collapse = ", "))
  as.character(x)
}

variable_location <- function(i, v) {
  if (!is_blank(v$name)) sprintf("variables[%d] (%s)", i, v$name) else sprintf("variables[%d]", i)
}

#' A YAML sequence of scalar strings round-trips through `yaml` as either an
#' atomic character vector, or (before ever being written) an R list of
#' length-1 character elements - accept both.
#' @keywords internal
#' @noRd
is_string_list <- function(x) {
  is.character(x) || (is.list(x) && all(vapply(x, function(e) is.character(e) && length(e) == 1, logical(1))))
}

#' Stop with a formatted error if a definition fails validation
#'
#' @param def a harmonization definition list
#' @return the definition, invisibly, if valid
#' @export
assert_valid_definition <- function(def) {
  result <- validate_definition(def)
  if (!result$valid) {
    stop(
      "Invalid harmonization definition:\n  - ", paste(result$errors, collapse = "\n  - "),
      call. = FALSE
    )
  }
  invisible(def)
}
