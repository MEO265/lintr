#' Avoid exact comparisons with floating-point literals
#'
#' Rounding can make `0.1 * 3 == 0.3` return `FALSE`. This linter checks
#' `==`, `!=`, `%in%`, and `match()` for floating-point literals. For elementwise
#' comparisons, choose a tolerance `eps` appropriate for the scale of the data.
#' For `%in%` and `match()`, decide how to handle missing values and multiple
#' matches. The examples below assume finite inputs and a scalar lookup value.
#'
#' @param lint_implicit_integer Logical, default `TRUE`. Set to `FALSE` to skip
#'   plain numeric literals like `3` and `0x1e`. Fractions such as `1 / 10` are still checked.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "x == 0.3",
#'   linters = float_comparison_linter()
#' )
#'
#' lint(
#'   text = "x %in% c(0.1, 0.2)",
#'   linters = float_comparison_linter()
#' )
#'
#' lint(
#'   text = "match(x, c(0.1, 0.2))",
#'   linters = float_comparison_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "abs(x - 0.3) < eps",
#'   linters = float_comparison_linter()
#' )
#'
#' lint(
#'   text = "any(abs(x - c(0.1, 0.2)) < eps)",
#'   linters = float_comparison_linter()
#' )
#'
#' lint(
#'   text = "which(abs(x - c(0.1, 0.2)) < eps)[1L]",
#'   linters = float_comparison_linter()
#' )
#'
#' @evalRd rd_tags("float_comparison_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
float_comparison_linter <- function(lint_implicit_integer = TRUE) {
  integer_literal_filter <- if (lint_implicit_integer) {
    ""
  } else {
    "
      and (
        contains(text(), '.')
        or (
          (starts-with(text(), '0x') or starts-with(text(), '0X'))
          and (contains(text(), 'p') or contains(text(), 'P'))
        )
        or (
          not(starts-with(text(), '0x') or starts-with(text(), '0X'))
          and (contains(text(), 'e') or contains(text(), 'E'))
        )
      )
    "
  }

  non_integer_const <- glue("
    NUM_CONST[
      not(starts-with(text(), 'NA'))
      and not(text() = 'TRUE')
      and not(text() = 'FALSE')
      and not(text() = 'Inf' or text() = 'NaN')
      and not(substring(text(), string-length(text())) = 'L')
      {integer_literal_filter}
    ]
  ")

  # A call also has parentheses, but its function expression precedes the opening parenthesis.
  wrapper <- "OP-LEFT-PAREN[not(preceding-sibling::expr)] or ((OP-PLUS or OP-MINUS) and count(expr) = 1)"
  numeric_literal <- glue("NUM_CONST or (({wrapper}) and expr[NUM_CONST])")

  # R parses -1/10 as (-1)/10. In -(1/10), the parentheses separate the sign from OP-SLASH.
  non_integer_division <- glue("
    OP-SLASH
    and expr[1][{numeric_literal}]
    and expr[2][{numeric_literal}]
  ")

  literal_or_division <- glue("
    {non_integer_const}
    or ({non_integer_division})
  ")

  base_non_integer_expr <- glue("
    {literal_or_division}
    or (({wrapper}) and expr[{literal_or_division}])
    or (({wrapper}) and expr[{wrapper}]/expr[{literal_or_division}])
  ")

  non_integer_c_call <- glue("
    expr[1][SYMBOL_FUNCTION_CALL[text() = 'c']]
    and expr[{base_non_integer_expr}]
  ")

  non_integer_expr <- glue("
    {base_non_integer_expr}
    or (
      {non_integer_c_call}
    )
  ")

  exact_comparisons <- infix_metadata$xml_tag[infix_metadata$string_value %in% c("==", "!=")]
  xpath <- glue("
    (//{exact_comparisons[1L]} | //{exact_comparisons[2L]} | //SPECIAL[text() = '%in%'])[
      parent::expr[expr[{non_integer_expr}]]
    ]
  ")
  is_numeric_xpath <- glue("boolean({non_integer_expr})")
  pipes <- setdiff(magrittr_pipes, "%$%")
  pipe_lhs_xpath <- glue("
    parent::expr[preceding-sibling::PIPE or preceding-sibling::SPECIAL[{xp_text_in_table(pipes)}]]
      /preceding-sibling::expr[1]
  ")

  # Only x and table are compared. A numeric nomatch value is a return value.
  has_numeric_input <- function(call) {
    # Skip method calls and match functions from other packages.
    if (xml_find_lgl_(call, "boolean(OP-DOLLAR or OP-AT or SYMBOL_PACKAGE[text() != 'base'])")) {
      return(FALSE)
    }

    call_args <- xml_find_all_(call, "following-sibling::expr")
    arg_names <- get_r_string(
      call_args,
      "preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]/preceding-sibling::*[not(self::COMMENT)][1]"
    )
    named_input <- pmatch(arg_names, c("x", "table"), nomatch = 0L) > 0L
    # A placeholder gives the piped value an explicit argument position.
    pipe_lhs <- xml_find_all_(call, pipe_lhs_xpath)
    placeholder <- xml_find_lgl_(call_args, "boolean(PLACEHOLDER or SYMBOL[text() = '.'])")
    implicit_input <- length(pipe_lhs) > 0L && !any(placeholder)
    n_positional <- 2L - sum(named_input) - implicit_input
    positional <- is.na(arg_names) & cumsum(is.na(arg_names)) <= n_positional
    inputs <- named_input | positional
    piped_input <- implicit_input || any(placeholder & inputs)
    if (piped_input && any(xml_find_lgl_(pipe_lhs, is_numeric_xpath))) {
      return(TRUE)
    }
    any(xml_find_lgl_(call_args[inputs], is_numeric_xpath))
  }

  Linter(linter_level = "expression", function(source_expression) {
    xml <- source_expression$xml_parsed_content

    comparisons <- xml_find_all_(xml, xpath)
    matches <- source_expression$xml_find_function_calls("match")
    matches <- matches[vapply(matches, has_numeric_input, logical(1L))]
    equality_message <- "Avoid equality comparisons with non-integer numerics. Consider abs(x - y) < eps."
    lookup_message <- "Avoid equality comparisons with non-integer numerics. Consider a tolerance-based lookup."
    c(
      xml_nodes_to_lints(
        comparisons, source_expression,
        lint_message = ifelse(xml_name_(comparisons) %in% exact_comparisons, equality_message, lookup_message),
        type = "warning"
      ),
      xml_nodes_to_lints(
        xml_find_all_(matches, "SYMBOL_FUNCTION_CALL"), source_expression,
        lint_message = lookup_message, type = "warning"
      )
    )
  })
}
