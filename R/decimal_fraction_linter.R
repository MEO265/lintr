#' Use reduced fractions before rounding
#'
#' Multiplication or division by a decimal literal can put a result just
#' across an integer boundary. For example, `floor(0.3 / 0.1)` returns 2,
#' while `floor(0.3 * 10)` returns 3. This linter suggests reduced fractions
#' inside `as.integer()`, `ceiling()`, `floor()`, and `trunc()`.
#' The replacement can still round, so check that it suits your inputs.
#' Binary-exact factors such as `0.5` are skipped. The intermediate product
#' can overflow to `Inf` even when the original result is finite.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "as.integer(x * 0.14)",
#'   linters = decimal_fraction_linter()
#' )
#'
#' lint(
#'   text = "floor(x / 0.1)",
#'   linters = decimal_fraction_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "as.integer((x * 7.0) / 50.0)",
#'   linters = decimal_fraction_linter()
#' )
#'
#' lint(
#'   text = "floor(x * 10.0)",
#'   linters = decimal_fraction_linter()
#' )
#'
#' @evalRd rd_tags("decimal_fraction_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
# nolint next: cyclocomp_linter. Helpers in factory inflate complexity (gaborcsardi/cyclocomp#30).
decimal_fraction_linter <- function() {
  tracked_funs <- c("as.integer", "ceiling", "floor", "trunc")
  # Require one literal per call. For division the literal must be the divisor.
  argument_xpath <- "parent::expr[not(OP-COMMA) and expr[2][
      (OP-STAR or (OP-SLASH and expr[2]//NUM_CONST))
      and count(.//NUM_CONST) = 1
      and .//NUM_CONST[
        contains(text(), '.')
        or contains(translate(text(), 'E', 'e'), 'e-')
      ]
    ]]"

  reduced_fraction <- function(number) {
    # NUM_CONST also includes complex, hexadecimal and integer literals.
    if (is.na(number) || grepl("[iLxX]", number)) {
      return(NULL)
    }
    split_exp <- strsplit(number, "[eE]")[[1L]]
    exponent <- if (length(split_exp) > 1L) as.numeric(split_exp[[2L]]) else 0L
    parts <- strsplit(split_exp[[1L]], ".", fixed = TRUE)[[1L]]
    digits <- sub("0+$", "", paste(parts, collapse = ""))
    places <- nchar(digits) - nchar(parts[[1L]]) - exponent
    if (!nzchar(digits) || places < 1L || places > 9L) {
      return(NULL)
    }
    # A fraction over 10^n is binary-exact if all n factors of 5 cancel.
    numerator <- as.numeric(digits)
    if (numerator > .Machine[["integer.max"]] || numerator %% 5L^places == 0L) {
      return(NULL)
    }
    denominator <- 10L^places
    a <- numerator
    b <- denominator
    while (b != 0L) {
      remainder <- a %% b
      a <- b
      b <- remainder
    }
    c(numerator = numerator %/% a, denominator = denominator %/% a)
  }

  filter_decimal_fractions <- function(bad_expr, other_factor, operator, is_negative, fractions) {
    has_fraction <- !is.na(other_factor) & vapply(fractions, Negate(is.null), logical(1L))
    list(
      bad_expr = bad_expr[has_fraction],
      other_factor = other_factor[has_fraction],
      operator = operator[has_fraction],
      is_negative = is_negative[has_fraction],
      fractions = fractions[has_fraction]
    )
  }

  build_decimal_fraction_message <- function(fractions, call_names, other_factor, operator, is_negative) {
    vapply(seq_along(fractions), function(idx) {
      fraction <- fractions[[idx]]
      sign_factor <- if (is_negative[[idx]]) -1L else 1L
      numerator <- sign_factor * fraction[["numerator"]]
      denominator <- fraction[["denominator"]]
      if (operator[[idx]] == "OP-SLASH") {
        numerator <- sign_factor * fraction[["denominator"]]
        denominator <- fraction[["numerator"]]
      }
      has_mult_part <- numerator != 1L
      has_div_part <- denominator != 1L
      # Keep multiplication in double precision even when the other factor is an integer.
      mult_part <- if (has_mult_part) sprintf(" * %d.0", numerator) else ""
      div_part <- if (has_div_part) sprintf(" / %dL", denominator) else ""
      replacement_template <- if (has_mult_part && has_div_part) "%s((%s%s)%s)" else "%s(%s%s%s)"
      replacement <- sprintf(
        replacement_template,
        call_names[[idx]],
        other_factor[[idx]],
        mult_part,
        div_part
      )
      sprintf(
        "Use %s to avoid floating-point rounding.",
        replacement
      )
    }, character(1L))
  }

  Linter(linter_level = "expression", function(source_expression) {
    xml_calls <- source_expression$xml_find_function_calls(tracked_funs)
    if (length(xml_calls) == 0L) {
      return(list())
    }

    bad_expr <- xml_find_all_(xml_calls, argument_xpath)
    if (length(bad_expr) == 0L) {
      return(list())
    }

    bad_expr <- strip_comments_from_subtree(bad_expr)
    arg_expr <- xml_find_all_(bad_expr, "expr[2]")
    operands <- xml_find_all_(arg_expr, "expr")
    is_numeric_child <- xml_find_lgl_(operands, "boolean(.//NUM_CONST)")
    # Keep whitespace between tokens, e.g. in (if (flag) x else y).
    other_factor <- vapply(operands[!is_numeric_child], function(node) {
      tryCatch(deparse1(xml2lang(node)), error = function(e) NA_character_)
    }, character(1L))
    operator <- xml_find_chr_(arg_expr, "name(OP-STAR | OP-SLASH)")

    # A number inside a function call or another calculation isn't itself the factor.
    factors <- lapply(operands[is_numeric_child], unwrap_parens)
    is_negative <- vapply(factors, xml_find_lgl_, logical(1L), xpath = "boolean(OP-MINUS)")
    fractions <- lapply(factors, function(factor) {
      if (xml_find_lgl_(factor, "boolean((OP-MINUS or OP-PLUS) and count(expr) = 1)")) {
        factor <- unwrap_parens(xml_find_first_(factor, "expr"))
      }
      literal <- xml_find_first_(factor, "NUM_CONST")
      reduced_fraction(xml_text(literal))
    })
    filtered <- filter_decimal_fractions(
      bad_expr = bad_expr,
      other_factor = other_factor,
      operator = operator,
      is_negative = is_negative,
      fractions = fractions
    )
    if (length(filtered[["bad_expr"]]) == 0L) {
      return(list())
    }

    call_names <- xp_call_name(filtered[["bad_expr"]], depth = 1L)
    lint_message <- build_decimal_fraction_message(
      fractions = filtered[["fractions"]],
      call_names = call_names,
      other_factor = filtered[["other_factor"]],
      operator = filtered[["operator"]],
      is_negative = filtered[["is_negative"]]
    )

    xml_nodes_to_lints(
      xml_find_all_(filtered[["bad_expr"]], "expr[2]//NUM_CONST"),
      source_expression = source_expression,
      lint_message = lint_message,
      type = "warning"
    )
  })
}
