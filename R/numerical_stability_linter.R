#' Prefer numerically stable functions
#'
#' Detect expressions that lose accuracy through cancellation, underflow, or
#' overflow and recommend specialized functions. The linted code is never
#' evaluated. Suggestions are warnings, not automatic edits.
#'
#' @param assume_real_numeric Logical, default `TRUE`. Assume that unknown
#'   inputs to arithmetic, `log()`, and `exp()` are ordinary real numeric
#'   vectors. Set to `FALSE` to disable the `log1p()`, `expm1()`, `plogis()`,
#'   and `qlogis()` rules and the log-sum-exp heuristic. These checks skip
#'   explicit complex inputs. In particular, `log1p()` and `expm1()` do not
#'   support complex numbers.
#' @param include_heuristics Logical, default `FALSE`. Also report log-sum-exp
#'   expressions and direct logarithms of `gamma()`, `factorial()`, and
#'   `choose()`. These hints require reviewing the domain of the inputs;
#'   their logarithmic counterparts compute logarithms of absolute values.
#'
#' @section Recognized replacements:
#' * `log(1 + x)`, `log(x + 1)`, and `log(1 - x)` suggest `log1p()`.
#' * `exp(x) - 1` and `1 - exp(x)` suggest `expm1()`.
#' * `1 / (1 + exp(-x))` and `exp(x) / (1 + exp(x))` suggest `stats::plogis()`.
#' * `log(p / (1 - p))` suggests `stats::qlogis()`.
#' * `log(beta(a, b))` suggests `lbeta()`. Logarithms of absolute values of
#'   `gamma()`, `factorial()`, and `choose()` suggest their logarithmic APIs.
#' * `log(dnorm(x))` and analogous standard stats density calls suggest
#'   `log = TRUE`; distribution functions suggest `log.p = TRUE`.
#' * `1 - pnorm(x)` suggests the opposite `lower.tail` setting.
#'   `log(1 - pnorm(x))` combines this with `log.p = TRUE`.
#' * `qnorm(1 - p)` and analogous quantile calls suggest the opposite tail.
#'
#' @section Scope:
#' Unqualified calls are assumed to refer to the standard base/stats functions.
#' Explicit calls from other namespaces are ignored. Local function masking and
#' S3/S4 dispatch cannot be resolved statically. Named, partially named, and
#' positional arguments are matched against the standard function signatures.
#' Calls with missing arguments, `...`, or unknown log/tail flags are skipped.
#' Non-natural logarithms are skipped. Rewrites removing repeated evaluations
#' are restricted to repeated symbols or numeric constants.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "log(1 + x)",
#'   linters = numerical_stability_linter()
#' )
#'
#' lint(
#'   text = "exp(x) - 1",
#'   linters = numerical_stability_linter()
#' )
#'
#' lint(
#'   text = "log(1 - pnorm(x))",
#'   linters = numerical_stability_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "log1p(x)",
#'   linters = numerical_stability_linter()
#' )
#'
#' lint(
#'   text = "expm1(x)",
#'   linters = numerical_stability_linter()
#' )
#'
#' lint(
#'   text = "pnorm(x, lower.tail = FALSE, log.p = TRUE)",
#'   linters = numerical_stability_linter()
#' )
#'
#' @evalRd rd_tags("numerical_stability_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
# nolint next: cyclocomp_linter. Helpers in factory inflate complexity (gaborcsardi/cyclocomp#30).
numerical_stability_linter <- function(assume_real_numeric = TRUE, include_heuristics = FALSE) {
  if (!is_true_false(assume_real_numeric)) {
    cli_abort("{.arg assume_real_numeric} must be TRUE or FALSE.")
  }
  if (!is_true_false(include_heuristics)) {
    cli_abort("{.arg include_heuristics} must be TRUE or FALSE.")
  }

  distributions <- c(
    "beta", "binom", "cauchy", "chisq", "exp", "f", "gamma", "geom", "hyper",
    "lnorm", "logis", "nbinom", "norm", "pois", "signrank", "t", "unif", "weibull", "wilcox"
  )
  density_names <- paste0("d", distributions)
  probability_names <- c(paste0("p", distributions), "ptukey")
  quantile_names <- c(paste0("q", distributions), "qtukey")
  call_names <- c("log", quantile_names)
  operator_names <- c("exp", probability_names)
  trigger_funs <- c(call_names, operator_names)

  # A pipe can supply an argument that is missing from the call in the parse tree.
  call_xpath <- glue("
    parent::expr[
      not(preceding-sibling::PIPE or preceding-sibling::SPECIAL[{xp_text_in_table(magrittr_pipes)}])
    ]
  ")
  operator_xpath <- "
    //OP-MINUS[preceding-sibling::expr]/parent::expr
    | //OP-SLASH/parent::expr
  "

  signatures <- with_namespace_cache("numerical_stability_signatures", {
    definitions <- c(
      mget(c("log", "exp", "abs", "beta", "gamma", "factorial", "choose"), asNamespace("base")),
      mget(c(density_names, probability_names, quantile_names), asNamespace("stats"))
    )
    lapply(definitions, function(definition) {
      if (is.primitive(definition)) definition <- args(definition)
      required <- names(which(vapply(formals(definition), identical, logical(1L), quote(expr = ))))
      # Central F/t distributions omit ncp.
      list(definition = definition, required = setdiff(required, "ncp"))
    })
  })

  component_paths <- function(node) {
    vapply(xml_find_all_(node, "expr"), function(component) {
      xml2::xml_path(unwrap_parens(component))
    }, character(1L))
  }

  unwrap <- function(expr) {
    while (is.call(expr) && identical(expr[[1L]], as.name("(")) && length(expr) == 2L) {
      expr <- expr[[2L]]
    }
    expr
  }

  call_name <- function(expr, package = "base") {
    expr <- unwrap(expr)
    if (!is.call(expr)) return("")
    call_head <- expr[[1L]]
    if (is.symbol(call_head)) return(as.character(call_head))
    if (!is.call(call_head) || length(call_head) != 3L) return("")
    if (!is.symbol(call_head[[1L]]) || !is.symbol(call_head[[3L]])) return("")
    if (!as.character(call_head[[1L]]) %in% c("::", ":::")) return("")
    if (!identical(call_head[[2L]], as.name(package))) return("")
    as.character(call_head[[3L]])
  }

  match_call <- function(expr, name, package = "base") {
    expr <- unwrap(expr)
    if (call_name(expr, package) != name) return(NULL)
    actual <- as.list(expr)[-1L]
    invalid <- vapply(actual, identical, logical(1L), quote(expr = )) |
      vapply(actual, identical, logical(1L), quote(...))
    if (any(invalid)) return(NULL)
    call_signature <- signatures[[name]]
    # Partially named arguments are supported even when their warnings are fatal.
    matched <- tryCatch(
      suppressWarnings(match.call(call_signature$definition, expr, expand.dots = FALSE, envir = baseenv())),
      error = function(e) NULL
    )
    if (is.null(matched)) return(NULL)
    arguments <- as.list(matched)[-1L]
    required <- call_signature$required
    # Negative binomial calls supply prob OR mu.
    if (endsWith(name, "nbinom") && any(c("prob", "mu") %in% names(arguments))) {
      required <- setdiff(required, c("prob", "mu"))
    }
    if (!all(required %in% names(arguments))) return(NULL)
    arguments
  }

  is_operator <- function(expr, operator, n = 2L) {
    expr <- unwrap(expr)
    is.call(expr) && identical(expr[[1L]], as.name(operator)) && length(expr) == n + 1L
  }

  is_one <- function(expr) {
    expr <- unwrap(expr)
    if (is_operator(expr, "+", 1L)) expr <- unwrap(expr[[2L]])
    is.numeric(expr) && !is.complex(expr) && length(expr) == 1L && !is.na(expr) && expr == 1L
  }

  unit_offset <- function(expr, subtract = FALSE) {
    expr <- unwrap(expr)
    if (is_operator(expr, "+")) {
      if (is_one(expr[[2L]])) return(expr[[3L]])
      if (is_one(expr[[3L]])) return(expr[[2L]])
    }
    if (subtract && is_operator(expr, "-") && is_one(expr[[2L]])) {
      return(negate(expr[[3L]]))
    }
    NULL
  }

  has_complex <- function(expr) {
    if (is.complex(expr)) return(TRUE)
    if (!is.call(expr)) return(FALSE)
    if (call_name(expr) %in% c("complex", "as.complex")) return(TRUE)
    parts <- as.list(expr)
    parts <- parts[!vapply(parts, identical, logical(1L), quote(expr = ))]
    any(vapply(parts, has_complex, logical(1L)))
  }

  suggestion_text <- function(expr) {
    # A probability just below 1 must not round to 1 in the suggestion.
    lines <- deparse(expr, width.cutoff = 500L, control = c("keepNA", "keepInteger", "niceNames", "digits17"))
    # Joining the lines of a block with spaces can lose statement separators.
    if (length(lines) != 1L) return(NULL)
    lines
  }

  suggest <- function(expr) {
    suggestion <- suggestion_text(expr)
    if (is.null(suggestion)) return(NULL)
    paste0("Use ", suggestion, " for better numerical stability.")
  }

  new_call <- function(name, arguments, original) {
    original <- unwrap(original)
    call_head <- original[[1L]]
    if (is.call(call_head)) {
      call_head[[3L]] <- as.name(name)
    } else {
      call_head <- as.name(name)
    }

    # Keep the matched names when the caller supplied arguments out of order.
    # For positional calls, name only the flags that explain the replacement.
    if (is.null(names(original))) {
      names(arguments)[!names(arguments) %in% c("log", "log.p", "lower.tail")] <- ""
    } else if (names(original)[2L] == "" && names(arguments)[1L] %in% c("x", "q", "p")) {
      names(arguments)[1L] <- ""
    }
    as.call(c(list(call_head), arguments))
  }

  logical_flag <- function(arguments, name, default) {
    if (!name %in% names(arguments)) return(default)
    value <- unwrap(arguments[[name]])
    if (is_true_false(value)) return(value)
    NA
  }

  probability_call <- function(expr, logarithm = FALSE, complement = FALSE) {
    name <- call_name(expr, "stats")
    if (!name %in% probability_names) return(NULL)
    arguments <- match_call(expr, name, "stats")
    if (is.null(arguments) || !identical(logical_flag(arguments, "log.p", FALSE), FALSE)) return(NULL)
    if (complement) {
      lower <- logical_flag(arguments, "lower.tail", TRUE)
      if (is.na(lower)) return(NULL)
      arguments$lower.tail <- !lower
    }
    if (logarithm) arguments$log.p <- TRUE
    new_call(name, arguments, expr)
  }

  complement_arg <- function(expr) {
    expr <- unwrap(expr)
    if (is_operator(expr, "-") && is_one(expr[[2L]])) return(expr[[3L]])
    NULL
  }

  replacement_for <- function(expr) {
    expr <- unwrap(expr)
    log_args <- match_call(expr, "log")
    # Even an explicitly supplied natural base is skipped: evaluating it may have side effects.
    if (!is.null(log_args) && !"base" %in% names(log_args)) {
      return(log_replacement(unwrap(log_args$x)))
    }
    complement <- complement_arg(expr)
    if (!is.null(complement)) {
      replacement <- probability_call(complement, complement = TRUE)
      if (!is.null(replacement)) return(suggest(replacement))
    }
    replacement <- quantile_call(expr)
    if (!is.null(replacement)) return(suggest(replacement))
    if (!assume_real_numeric) return(NULL)
    replacement <- real_replacement(expr)
    if (!is.null(replacement) && !has_complex(expr)) return(suggest(replacement))
    NULL
  }

  quantile_call <- function(expr) {
    name <- call_name(expr, "stats")
    if (!name %in% quantile_names) return(NULL)
    arguments <- match_call(expr, name, "stats")
    if (is.null(arguments) || !identical(logical_flag(arguments, "log.p", FALSE), FALSE)) return(NULL)
    probability <- complement_arg(arguments$p)
    lower <- logical_flag(arguments, "lower.tail", TRUE)
    if (is.null(probability) || is.na(lower)) return(NULL)
    arguments$p <- probability
    arguments$lower.tail <- !lower
    new_call(name, arguments, expr)
  }

  log_replacement <- function(expr) {
    complement <- complement_arg(expr)
    replacement <- probability_call(complement %||% expr, logarithm = TRUE, complement = !is.null(complement))
    if (!is.null(replacement)) return(suggest(replacement))
    density_call <- log_density_call(expr)
    if (!is.null(density_call)) return(suggest(density_call))
    special <- special_log(expr)
    if (!is.null(special)) return(special)
    if (!assume_real_numeric) return(NULL)
    replacement <- real_log(expr)
    if (!is.null(replacement) && !has_complex(expr)) return(suggest(replacement))
    if (include_heuristics && is_log_sum_exp(expr) && !has_complex(expr)) {
      return(paste(
        "Consider a stable log-sum-exp implementation such as matrixStats::logSumExp();",
        "check empty inputs, missing values, and infinite values before replacing."
      ))
    }
    NULL
  }

  log_density_call <- function(expr) {
    name <- call_name(expr, "stats")
    if (!name %in% density_names) return(NULL)
    arguments <- match_call(expr, name, "stats")
    if (is.null(arguments) || !identical(logical_flag(arguments, "log", FALSE), FALSE)) return(NULL)
    arguments$log <- TRUE
    new_call(name, arguments, expr)
  }

  real_log <- function(expr) {
    shifted <- unit_offset(expr, subtract = TRUE)
    if (!is.null(shifted)) return(call("log1p", shifted))
    if (!is_operator(expr, "/")) return(NULL)
    probability <- unwrap(expr[[2L]])
    other <- complement_arg(expr[[3L]])
    if (same_value(other, probability)) {
      return(call("qlogis", probability))
    }
    NULL
  }

  special_log <- function(expr) {
    absolute <- match_call(expr, "abs")
    inner <- if (is.null(absolute)) expr else unwrap(absolute$x)
    name <- call_name(inner)
    replacements <- c(beta = "lbeta", gamma = "lgamma", factorial = "lfactorial", choose = "lchoose")
    if (!name %in% names(replacements)) return(NULL)
    arguments <- match_call(inner, name)
    if (is.null(arguments)) return(NULL)
    conditional <- name != "beta" && is.null(absolute)
    if (conditional && !include_heuristics) return(NULL)
    replacement <- new_call(replacements[[name]], arguments, inner)
    if (conditional) {
      suggestion <- suggestion_text(replacement)
      if (is.null(suggestion)) return(NULL)
      return(paste0(
        "Consider ", suggestion, " only where ", name,
        "() is non-negative; the replacement computes the logarithm of its absolute value."
      ))
    }
    suggest(replacement)
  }

  real_replacement <- function(expr) {
    replacement <- expm1_call(expr)
    if (!is.null(replacement)) return(replacement)
    if (!is_operator(expr, "/")) return(NULL)
    denominator <- unit_offset(expr[[3L]])
    arguments <- match_call(denominator, "exp")
    if (is.null(arguments)) return(NULL)
    exponent <- unwrap(arguments$x)
    if (is_one(expr[[2L]])) {
      return(call("plogis", negate(exponent)))
    }
    numerator <- match_call(expr[[2L]], "exp")
    if (is.null(numerator)) return(NULL)
    if (same_value(numerator$x, exponent)) {
      return(call("plogis", exponent))
    }
    NULL
  }

  same_value <- function(left, right) {
    repeatable <- is.symbol(right) || (is.numeric(right) && !is.complex(right) && length(right) == 1L)
    repeatable && identical(unwrap(left), right)
  }

  negate <- function(expr) {
    expr <- unwrap(expr)
    if (is_operator(expr, "-", 1L)) return(expr[[2L]])
    if (is.symbol(expr) || is.numeric(expr)) return(call("-", expr))
    call("-", call("(", expr))
  }

  expm1_call <- function(expr) {
    if (!is_operator(expr, "-")) return(NULL)
    left <- unwrap(expr[[2L]])
    right <- unwrap(expr[[3L]])
    if (is_one(right)) {
      arguments <- match_call(left, "exp")
      if (!is.null(arguments)) return(call("expm1", arguments$x))
    }
    if (is_one(left)) {
      arguments <- match_call(right, "exp")
      if (!is.null(arguments)) return(call("-", call("expm1", arguments$x)))
    }
    NULL
  }

  is_log_sum_exp <- function(expr) {
    if (is_operator(expr, "+")) {
      return(!is.null(match_call(expr[[2L]], "exp")) &&
               !is.null(match_call(expr[[3L]], "exp")))
    }
    if (call_name(expr) != "sum") return(FALSE)
    arguments <- as.list(expr)[-1L]
    if (length(arguments) != 1L || (!is.null(names(arguments)) && nzchar(names(arguments)[1L]))) return(FALSE)
    !is.null(match_call(arguments[[1L]], "exp"))
  }

  Linter(linter_level = "expression", function(source_expression) {
    # The call cache indexes setters under their replacement names, e.g. log<-.
    calls <- source_expression$xml_find_function_calls(trigger_funs, keep_names = TRUE)
    if (length(calls) == 0L) return(list())
    candidates <- xml_find_all_(calls[names(calls) %in% call_names], call_xpath)
    if (any(names(calls) %in% operator_names)) {
      # Visit calls first so log(1 - pnorm(x)) suppresses the inner subtraction.
      operators <- xml_find_all_(source_expression$xml_parsed_content, operator_xpath)
      candidates <- combine_nodesets(candidates, operators)
    }
    covered_paths <- character()
    lints <- list()
    for (node in candidates) {
      # Report a combined replacement once, rather than also linting its parts.
      if (xml2::xml_path(node) %in% covered_paths) next
      expr <- xml2lang(node)
      lint_message <- replacement_for(expr)
      if (is.null(lint_message)) next
      covered_paths <- c(covered_paths, component_paths(node))
      lints[[length(lints) + 1L]] <- xml_nodes_to_lints(
        node, source_expression, lint_message = lint_message, type = "warning"
      )
    }
    lints
  })
}
