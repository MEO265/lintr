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
  # For a pipe, the argument is on the left.
  argument_xpath <- "
    parent::expr[not(OP-COMMA or preceding-sibling::PIPE or preceding-sibling::SPECIAL[text() = '%>%'])]/expr[2]
    | parent::expr[not(expr[2]) and preceding-sibling::PIPE]/preceding-sibling::expr[1]
    | parent::expr[not(expr[2]) and preceding-sibling::SPECIAL[text() = '%>%']]/preceding-sibling::expr[1]
  "
  # Exclude methods and calls to other packages.
  call_xpath <- "boolean(not(OP-DOLLAR or OP-AT or SYMBOL_PACKAGE[text() != 'base']))"

  reduced_fraction <- function(number) {
    # NUM_CONST also includes complex, hexadecimal and integer literals.
    if (grepl("[iLxX]", number)) {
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

  # Only direct operands can be factors. The other operand may contain
  # constants of its own, as in x[1L] * 0.1 or sum(x, na.rm = TRUE) * 0.1.
  signed_literal <- function(node) {
    node <- unwrap_parens(node)
    signed <- xml_find_lgl_(node, "boolean((OP-MINUS or OP-PLUS) and count(expr) = 1)")
    negative <- signed && xml_find_lgl_(node, "boolean(OP-MINUS)")
    if (signed) {
      node <- unwrap_parens(xml_find_first_(node, "expr"))
    }
    list(literal = xml_find_all_(node, "NUM_CONST"), negative = negative)
  }

  suggestion <- function(fun) {
    arguments <- xml_find_all_(fun, argument_xpath)
    if (length(arguments) != 1L) {
      return(NULL)
    }
    arg <- unwrap_parens(arguments[[1L]])
    if (!xml_find_lgl_(arg, "boolean(OP-STAR or OP-SLASH)")) {
      return(NULL)
    }
    operands <- xml_find_all_(arg, "expr")
    factors <- lapply(operands, signed_literal)
    is_numeric <- vapply(factors, function(x) length(x$literal), integer(1L)) > 0L
    division <- xml_find_lgl_(arg, "boolean(OP-SLASH)")
    if (sum(is_numeric) != 1L || (division && is_numeric[1L])) {
      return(NULL)
    }
    decimal_factor <- factors[[which(is_numeric)]]
    fraction <- reduced_fraction(xml_text(decimal_factor$literal))
    if (is.null(fraction)) {
      return(NULL)
    }
    other <- tryCatch(xml2lang(operands[[which(!is_numeric)]]), error = function(e) NULL)
    if (is.null(other) || (is.call(other) && identical(other[[1L]], quote(`{`)))) {
      return(NULL)
    }
    if (division) {
      fraction <- rev(fraction)
    }
    numerator <- fraction[[1L]]
    denominator <- fraction[[2L]]
    if (decimal_factor$negative) {
      numerator <- -numerator
    }
    if (numerator == -1L) {
      other <- call("-", other)
    }
    replacement <- deparse1(other)
    # Multiply in double precision to avoid overflowing integer inputs.
    if (abs(numerator) == 1L) {
      replacement <- sprintf("%s / %dL", replacement, denominator)
    } else if (denominator == 1L) {
      replacement <- sprintf("%s * %d.0", replacement, numerator)
    } else {
      replacement <- sprintf("(%s * %d.0) / %d.0", replacement, numerator, denominator)
    }
    name <- get_r_string(fun, "SYMBOL_FUNCTION_CALL")
    if (xml_find_lgl_(fun, "boolean(SYMBOL_PACKAGE)")) {
      name <- paste0("base::", name)
    }
    list(
      literal = decimal_factor$literal,
      message = sprintf("Use %s(%s) to avoid floating-point rounding.", name, replacement)
    )
  }

  Linter(linter_level = "expression", function(source_expression) {
    calls <- source_expression$xml_find_function_calls(tracked_funs)
    calls <- calls[xml_find_lgl_(calls, call_xpath)]
    suggestions <- Filter(Negate(is.null), lapply(calls, suggestion))
    if (length(suggestions) == 0L) {
      return(list())
    }
    literals <- do.call(combine_nodesets, lapply(suggestions, `[[`, "literal"))
    messages <- vapply(suggestions, `[[`, character(1L), "message")
    xml_nodes_to_lints(literals, source_expression, messages, type = "warning")
  })
}
