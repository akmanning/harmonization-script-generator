#' Function/operator whitelist for expressions spliced into generated code (SPEC 5.3)
#'
#' Allow-list, not a block-list: an expression may call only these
#' operators/functions. Anything else (`system`, `eval`, `::`, `$`, `[[`,
#' assignment, ...) is rejected by [validate_expression()] simply by not
#' appearing here.
#' @keywords internal
#' @noRd
RULE_EXPR_ALLOWED_CALLS <- c(
  "(", "!", "&", "&&", "|", "||",
  "==", "!=", "<", "<=", ">", ">=",
  "+", "-", "*", "/",
  "is.na", "c", "%in%"
)

#' Bare symbols that are always allowed in an expression, regardless of `allowed_columns`
#' @keywords internal
#' @noRd
RULE_EXPR_ALLOWED_LITERALS <- c(
  "TRUE", "FALSE", "T", "F", "NA", "NA_real_", "NA_character_", "NA_integer_", "Inf", "NaN"
)

#' Validate that an expression string is safe to splice into generated R code
#'
#' Used for every user-authored expression a harmonization definition or rule
#' file can contain (derivation `conditions`, `case_when_generic` `when`
#' clauses, blanking-rule `when`, rule library `exclude_if`). Parses `expr`
#' and walks its syntax tree, requiring every call to be one of
#' [RULE_EXPR_ALLOWED_CALLS] and every bare symbol to be either a recognized
#' literal keyword or a name in `allowed_columns`. This allow-list approach
#' (rather than trying to blocklist dangerous calls) is what makes a
#' malformed or hostile expression - an unknown column, a disallowed
#' function call like `system()` - fail validation instead of ever being
#' compiled into a generated script.
#'
#' @param expr character scalar, an R expression as it would appear in a
#'   harmonization definition's `conditions`/`cases`/blanking-rule `when`, or
#'   a rule's `exclude_if`
#' @param allowed_columns character vector of column names the expression
#'   may reference; `NULL` (default) skips the column check and validates
#'   only the function/operator whitelist (used when the exact column
#'   universe for this exam/script isn't available yet, e.g. at
#'   rules.yaml-load time; [compile_rule()] always supplies it)
#' @return a list: `valid` (logical), `error` (character scalar message, `NA` if valid)
#' @export
validate_expression <- function(expr, allowed_columns = NULL) {
  if (is.null(expr) || length(expr) != 1 || is.na(expr) || !nzchar(trimws(expr))) {
    return(list(valid = FALSE, error = "expression must be a single non-empty string"))
  }

  parsed <- tryCatch(parse(text = expr), error = function(e) e)
  if (inherits(parsed, "error")) {
    return(list(valid = FALSE, error = sprintf(
      "could not parse expression '%s': %s", expr, conditionMessage(parsed)
    )))
  }
  if (length(parsed) != 1) {
    return(list(valid = FALSE, error = sprintf("expression '%s' must be a single R expression", expr)))
  }

  error <- NULL
  walk <- function(node) {
    if (!is.null(error)) return(invisible(NULL))
    if (is.symbol(node)) {
      nm <- as.character(node)
      if (nm %in% RULE_EXPR_ALLOWED_LITERALS) return(invisible(NULL))
      if (!is.null(allowed_columns) && !(nm %in% allowed_columns)) {
        error <<- sprintf("unknown column '%s' referenced in expression '%s'", nm, expr)
      }
      return(invisible(NULL))
    }
    if (is.call(node)) {
      fn <- node[[1]]
      fn_name <- if (is.symbol(fn)) as.character(fn) else NA_character_
      if (is.na(fn_name) || !(fn_name %in% RULE_EXPR_ALLOWED_CALLS)) {
        error <<- sprintf(
          "disallowed function call '%s' in expression '%s'",
          if (is.na(fn_name)) deparse(fn) else fn_name, expr
        )
        return(invisible(NULL))
      }
      for (arg in as.list(node)[-1]) walk(arg)
      return(invisible(NULL))
    }
    invisible(NULL) # a literal constant (numeric/character/logical) - always fine
  }
  walk(parsed[[1]])

  if (!is.null(error)) return(list(valid = FALSE, error = error))
  list(valid = TRUE, error = NA_character_)
}

#' Stop with a clear error if `expr` fails [validate_expression()]
#' @inheritParams validate_expression
#' @return `expr`, invisibly, if valid
#' @export
assert_valid_expression <- function(expr, allowed_columns = NULL) {
  result <- validate_expression(expr, allowed_columns)
  if (!result$valid) stop(result$error, call. = FALSE)
  invisible(expr)
}

#' Is `x` a syntactically valid, single R identifier?
#'
#' Used to guard every rule-file field that gets spliced into generated code
#' as a bare column name (`input`, `output`, `inputs`, ...) - these are
#' structured fields, not free-text expressions, but still must not be
#' usable as a code-injection vector.
#' @param x character scalar
#' @return logical scalar
#' @keywords internal
#' @noRd
is_valid_r_identifier <- function(x) {
  is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x) && make.names(x) == x
}

#' Stop with a clear error if `x` is not a valid R identifier
#' @param x character scalar to check
#' @param context short label for the error message (e.g. `"input"`)
#' @return `x`, invisibly, if valid
#' @keywords internal
#' @noRd
assert_valid_identifier <- function(x, context) {
  if (!is_valid_r_identifier(x)) {
    stop(sprintf("%s '%s' is not a syntactically valid R column name", context, one_line(x)), call. = FALSE)
  }
  invisible(x)
}
