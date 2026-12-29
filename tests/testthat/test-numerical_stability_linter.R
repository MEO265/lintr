patrick::with_parameters_test_that(
  "stable arithmetic replacements handle equivalent syntax for {input}",
  expect_lint(
    input,
    rex::rex(start, "Use ", expected, " for better numerical stability.", end),
    numerical_stability_linter()
  ),
  .cases = tibble::tribble(
    ~input,                                      ~expected,
    "log(1 + x)",                               "log1p(x)",
    "log(x + 1L)",                              "log1p(x)",
    "base::log(x = (1e0 + (x)))",               "log1p((x))",
    "base:::log(0x1 + x)",                      "log1p(x)",
    "log(+1 + x)",                              "log1p(x)",
    "log(1 - x)",                               "log1p(-x)",
    "log(1 - f(x))",                            "log1p(-f(x))",
    "log(1 - x[1L])",                           "log1p(-x[1L])",
    "log(1 - x^2)",                             "log1p(-x^2)",
    "log(1 - (x + y))",                         "log1p(-(x + y))",
    "exp(x) - 1",                               "expm1(x)",
    "(base::exp(x = x + y)) - (1.0)",           "expm1(x + y)",
    "1L - exp(x)",                              "-expm1(x)",
    "1 / (1 + exp(-x))",                        "plogis(x)",
    "1 / (1 + exp(x))",                         "plogis(-x)",
    "1 / (base::exp(-(x + y)) + 1)",            "plogis((x + y))",
    "1 / (1 + exp(x + y))",                     "plogis(-(x + y))",
    "exp(x) / (1 + exp(x))",                    "plogis(x)",
    "base::exp(x = (x)) / (base::exp(x) + 1L)", "plogis(x)",
    "log(p / (1 - p))",                         "qlogis(p)",
    "log((p) / (1 - (p)))",                     "qlogis(p)"
  )
)

patrick::with_parameters_test_that(
  "special logarithmic functions respect signs and argument matching for {input}",
  expect_lint(
    input,
    rex::rex(start, "Use ", expected, " for better numerical stability.", end),
    numerical_stability_linter()
  ),
  .cases = tibble::tribble(
    ~input,                                 ~expected,
    "log(beta(a, b))",                     "lbeta(a, b)",
    "log(beta(a, b = y))",                 "lbeta(a, b = y)",
    "base::log(base::beta(b = y, a = x))", "base::lbeta(a = x, b = y)",
    "log(beta(a, a = b))",                 "lbeta(a = b, b = a)",
    "log(abs(gamma(x)))",                  "lgamma(x)",
    "log(base::abs(base::factorial(x)))",  "base::lfactorial(x)",
    "log(abs(choose(n, k)))",              "lchoose(n, k)"
  )
)

patrick::with_parameters_test_that(
  "direct logarithms of {input} require heuristics",
  {
    expect_no_lint(input, numerical_stability_linter())
    expect_lint(
      input,
      "only where.*non-negative.*absolute value",
      numerical_stability_linter(include_heuristics = TRUE)
    )
  },
  input = c("log(gamma(x))", "log(factorial(x))", "log(choose(n, k))")
)

patrick::with_parameters_test_that(
  "density and probability replacements preserve matched arguments for {input}",
  expect_lint(
    input,
    rex::rex(start, "Use ", expected, " for better numerical stability.", end),
    numerical_stability_linter()
  ),
  .cases = tibble::tribble(
    ~input,                                                 ~expected,
    "log(dnorm(x))",                                       "dnorm(x, log = TRUE)",
    "log(dnorm(0, x = y, sd = 3))",                        "dnorm(x = y, mean = 0, sd = 3, log = TRUE)",
    "log(stats::dnorm(x))",                                "stats::dnorm(x, log = TRUE)",
    "log(stats::dnorm(x, 2, 3, FALSE))",                   "stats::dnorm(x, 2, 3, log = TRUE)",
    "log(dnorm(sd = 3, x = x, log = FALSE, mean = 2))",    "dnorm(x = x, mean = 2, sd = 3, log = TRUE)",
    "log(dgamma(x, shape = a, scale = s))",                "dgamma(x, shape = a, scale = s, log = TRUE)",
    "log(dnbinom(x, size = s, mu = m))",                   "dnbinom(x, size = s, mu = m, log = TRUE)",
    "log(pnorm(x))",                                       "pnorm(x, log.p = TRUE)",
    "log(1 - stats::pnorm(x))",                            "stats::pnorm(x, lower.tail = FALSE, log.p = TRUE)",
    "log(pnorm(x, 0, 1, FALSE, FALSE))",                   "pnorm(x, 0, 1, lower.tail = FALSE, log.p = TRUE)",
    "1 - pnorm(x)",                                        "pnorm(x, lower.tail = FALSE)",
    "1 - stats::pnorm(q = x, lower = FALSE)",              "stats::pnorm(q = x, lower.tail = TRUE)",
    "log(1 - pnorm(x))",                                   "pnorm(x, lower.tail = FALSE, log.p = TRUE)",
    "1 - pnorm(x, lower.tail = FALSE)",                    "pnorm(x, lower.tail = TRUE)",
    "log((1 - pnorm(x, lower.tail = FALSE)))",             "pnorm(x, lower.tail = TRUE, log.p = TRUE)",
    "qnorm(1 - p)",                                        "qnorm(p, lower.tail = FALSE)",
    "stats::qnorm(sd = s, p = 1 - p, lower.tail = FALSE)", "stats::qnorm(p = p, sd = s, lower.tail = TRUE)",
    "qnorm(1 - p, 2, 3, FALSE, FALSE)",                    "qnorm(p, 2, 3, lower.tail = TRUE, log.p = FALSE)",
    "qgamma(1 - p, shape = a, scale = s)",                 "qgamma(p, shape = a, scale = s, lower.tail = FALSE)"
  )
)

test_that("partial argument names work when partial matching warnings are errors", {
  withr::local_options(warn = 2L, warnPartialMatchArgs = TRUE)
  expect_lint(
    "1 - stats::pnorm(q = x, lower = FALSE)",
    rex::rex("stats::pnorm(q = x, lower.tail = TRUE)"),
    numerical_stability_linter()
  )
})

local({
  distributions <- c(
    beta = "x, 1, 2", binom = "x, 2, 0.5", cauchy = "x", chisq = "x, 2", exp = "x",
    f = "x, 2, 3", gamma = "x, 2", geom = "x, 0.5", hyper = "x, 2, 3, 1", lnorm = "x",
    logis = "x", nbinom = "x, 2, 0.5", norm = "x", pois = "x, 2", signrank = "x, 2",
    t = "x, 2", unif = "x", weibull = "x, 2", wilcox = "x, 2, 3"
  )
  patrick::with_parameters_test_that(
    "standard distribution signatures are covered for {distribution}",
    {
      linter <- numerical_stability_linter()
      expect_lint(paste0("log(d", distribution, "(", arguments, "))"), "log = TRUE", linter)
      expect_lint(paste0("log(p", distribution, "(", arguments, "))"), "log.p = TRUE", linter)
      expect_lint(paste0("1 - p", distribution, "(", arguments, ")"), "lower.tail = FALSE", linter)
      expect_lint(paste0("q", distribution, "(1 - ", arguments, ")"), "lower.tail = FALSE", linter)
    },
    distribution = names(distributions),
    arguments = unname(distributions)
  )
})

test_that("Tukey calls are covered without prefix guessing", {
  linter <- numerical_stability_linter()
  expect_lint("log(ptukey(x, 3, 10))", "log.p = TRUE", linter)
  expect_lint("qtukey(1 - p, 3, 10)", "lower.tail = FALSE", linter)
  expect_no_lint("log(dcustom(x))", linter)
  expect_no_lint("1 - pcustom(x)", linter)
  expect_no_lint("qcustom(1 - p)", linter)
})

test_that("already stable calls and unsafe near misses are ignored", {
  linter <- numerical_stability_linter()
  expect_no_lint("log1p(x)", linter)
  expect_no_lint("expm1(x)", linter)
  expect_no_lint("plogis(x)", linter)
  expect_no_lint("qlogis(p)", linter)
  expect_no_lint("lbeta(a, b)", linter)
  expect_no_lint("lgamma(x)", linter)
  expect_no_lint("log(x)", linter)
  expect_no_lint("log(2 + x)", linter)
  expect_no_lint("log(x - 1)", linter)
  expect_no_lint("log(1 + x + y)", linter)
  expect_no_lint("log(1 / (1 - p))", linter)
  expect_no_lint("log(1 + x, 10)", linter)
  expect_no_lint("log(1 + x, base = exp(1))", linter)
  expect_no_lint("log(x = 1 + x, b = 10)", linter)
  expect_no_lint("log10(1 + x)", linter)
  expect_no_lint("log2(1 + x)", linter)
  expect_no_lint("exp(x) - 2", linter)
  expect_no_lint("2 - exp(x)", linter)
  expect_no_lint("exp(x) + 1", linter)
  expect_no_lint("exp(x) / (1 + exp(y))", linter)
  expect_no_lint("2 / (1 + exp(-x))", linter)
  expect_no_lint("1 / (2 + exp(-x))", linter)
  expect_no_lint("exp(f()) / (1 + exp(f()))", linter)
  expect_no_lint("log(f() / (1 - f()))", linter)
  expect_no_lint("log(p / (1 - q))", linter)
  expect_no_lint("log(dnorm(x, log = TRUE))", linter)
  expect_no_lint("log(dnorm(x, 0, 1, TRUE))", linter)
  expect_no_lint("log(dnorm(x, log = flag))", linter)
  expect_no_lint("log(pnorm(x, log.p = TRUE))", linter)
  expect_no_lint("log(pnorm(x, log.p = flag))", linter)
  expect_no_lint("1 - pnorm(x, log.p = TRUE)", linter)
  expect_no_lint("1 - pnorm(x, log.p = flag)", linter)
  expect_no_lint("1 - pnorm(x, lower.tail = flag)", linter)
  expect_no_lint("1 - pnorm(x, lower.tail = T)", linter)
  expect_no_lint("qnorm(1 - p, log.p = TRUE)", linter)
  expect_no_lint("qnorm(1 - p, log.p = flag)", linter)
  expect_no_lint("qnorm(1 - p, lower.tail = flag)", linter)
  expect_no_lint("other::log(1 + x)", linter)
  expect_no_lint("other::exp(x) - 1", linter)
  expect_no_lint("log(other::dnorm(x))", linter)
  expect_no_lint("1 - other::pnorm(x)", linter)
  expect_no_lint("other::qnorm(1 - p)", linter)
  expect_no_lint("log(other::beta(a, b))", linter)
  expect_no_lint("1 / (1 + other::exp(-x))", linter)
  expect_no_lint("log(1 + 1i)", linter)
  expect_no_lint("exp(1i) - 1", linter)
  expect_no_lint("1 / (1 + exp(1i))", linter)
  expect_no_lint("log(1 + complex(real = x))", linter)
  expect_no_lint("log()", linter)
  expect_no_lint("log(x = )", linter)
  expect_no_lint("log(1 + x, extra = 1)", linter)
  expect_no_lint("log(1 + x, x = y)", linter)
  expect_no_lint("log(...)", linter)
  expect_no_lint("log(1 + x, ...)", linter)
  expect_no_lint("exp() - 1", linter)
  expect_no_lint("exp(...)-1", linter)
  expect_no_lint("exp(x, y) - 1", linter)
  expect_no_lint("log(dnorm())", linter)
  expect_no_lint("log(dnorm(x, ))", linter)
  expect_no_lint("log(dnorm(x, ...))", linter)
  expect_no_lint("log(dnorm(x, unknown = y))", linter)
  expect_no_lint("log(dbeta(x))", linter)
  expect_no_lint("log(beta(a))", linter)
  expect_no_lint("log(beta(a = x, a = y))", linter)
  expect_no_lint("qnorm()", linter)
  expect_no_lint("qnorm(p = )", linter)
  expect_no_lint("log(abs(gamma()))", linter)
  expect_no_lint("log(sum())", linter)
  expect_no_lint("log(sum(exp(x), na.rm = TRUE))", linter)
  expect_no_lint("# log(1 + x)", linter)
  expect_no_lint("'exp(x) - 1'", linter)
  expect_no_lint("obj$log(1 + x)", linter)
  expect_no_lint("obj$exp(x) - 1", linter)
})

test_that("dynamically selected functions are not assumed to be standard densities", {
  linter <- numerical_stability_linter()

  expect_no_lint('log(get("dnorm")(x))', linter)
  expect_no_lint('log(densities[["dnorm"]](x))', linter)
})

test_that("the log-sum-exp heuristic skips other aggregations and sums with extra arguments", {
  linter <- numerical_stability_linter(include_heuristics = TRUE)

  expect_no_lint("log(mean(exp(x)))", linter)
  expect_no_lint("log(sum(exp(x), na.rm = TRUE))", linter)
  expect_no_lint("log(sum(values = exp(x)))", linter)
})

test_that("log-sum-exp requires real inputs even with heuristics enabled", {
  linter <- numerical_stability_linter(include_heuristics = TRUE)
  expect_no_lint("log(sum(exp(1i)))", linter)
  expect_no_lint("log(exp(x) + exp(as.complex(y)))", linter)

  linter <- numerical_stability_linter(assume_real_numeric = FALSE, include_heuristics = TRUE)
  expect_no_lint("log(sum(exp(x)))", linter)
  expect_no_lint("log(exp(a) + exp(b))", linter)
  expect_lint("log(gamma(x))", "lgamma", linter)
})

test_that("configuration separates real numeric assumptions and heuristics", {
  linter <- numerical_stability_linter(assume_real_numeric = FALSE)
  expect_no_lint("log(1 + x)", linter)
  expect_no_lint("exp(x) - 1", linter)
  expect_no_lint("1 / (1 + exp(-x))", linter)
  expect_no_lint("log(p / (1 - p))", linter)
  expect_lint("log(pnorm(x))", "log.p = TRUE", linter)
  expect_lint("log(beta(a, b))", "lbeta", linter)
})

patrick::with_parameters_test_that(
  "log-sum-exp requires heuristics for {input}",
  {
    expect_no_lint(input, numerical_stability_linter())
    expect_lint(
      input, "Consider a stable log-sum-exp.*check empty inputs",
      numerical_stability_linter(include_heuristics = TRUE)
    )
  },
  input = c("log(sum(exp(x)))", "log(exp(a) + exp(b))")
)

patrick::with_parameters_test_that(
  "both options require a single logical value",
  {
    expect_error(numerical_stability_linter(assume_real_numeric = invalid), "assume_real_numeric.*TRUE or FALSE")
    expect_error(numerical_stability_linter(include_heuristics = invalid), "include_heuristics.*TRUE or FALSE")
  },
  invalid = list(NULL, NA, c(TRUE, FALSE), 1L, "yes"),
  .test_name = c("NULL", "NA", "logical vector", "integer", "character")
)

test_that("comments, parentheses, and nesting are handled", {
  linter <- numerical_stability_linter()
  expect_lint(
    trim_some("
      log(1 + # comment
        x)
    "),
    rex::rex("log1p(x)"),
    linter
  )
  expect_lint(
    trim_some("
      exp(# comment
        x) - 1
    "),
    rex::rex("expm1(x)"),
    linter
  )
  expect_lint(
    trim_some("
      log(1 - pnorm(# comment
        x))
    "),
    "lower.tail = FALSE, log.p = TRUE",
    linter
  )
  expect_lint("f <- function(x) log(1 + x)", "log1p", linter)
  expect_lint("log(1 + log(1 + y))", list("log1p", "log1p"), linter)
  expect_lint("exp(log(1 + y)) - 1", list("expm1", "log1p"), linter)
  expect_no_lint("x |> log()", linter)
  expect_lint("x |> (function(y) log(1 + y))()", "log1p", linter)
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("{
      a <- log(1 + x)
      b <- exp(y) - 1
      c <- log(1 - pnorm(z))
    }"),
    list(
      list(rex::rex("log1p(x)"), line_number = 2L, column_number = 8L, ranges = list(c(8L, 17L))),
      list(rex::rex("expm1(y)"), line_number = 3L, column_number = 8L, ranges = list(c(8L, 17L))),
      list("lower.tail = FALSE, log.p = TRUE", line_number = 4L, column_number = 8L, ranges = list(c(8L, 24L)))
    ),
    numerical_stability_linter()
  )
})

test_that("replacement calls are ignored but their assigned values are checked", {
  linter <- numerical_stability_linter()
  expect_no_lint("log(1 + x) <- 1", linter)
  expect_no_lint("qnorm(1 - p) <- 1", linter)
  expect_no_lint("base::log(1 + x) = 1", linter)
  expect_no_lint("1 -> stats::qnorm(1 - p)", linter)
  expect_lint("log(1 + x) <- exp(x) - 1", "expm1", linter)
  expect_lint("log(1 + x) <- log(1 + y)", rex::rex("log1p(y)"), linter)
})

test_that("only binary subtraction and division produce arithmetic suggestions", {
  linter <- numerical_stability_linter()
  expect_no_lint("-exp(x)", linter)
  expect_no_lint("-(x - y) / z", linter)
  expect_lint("-(exp(x) - 1)", "expm1", linter)
})

test_that("a piped input changes the position of explicit arguments", {
  linter <- numerical_stability_linter()
  expect_no_lint("x |> log(1 + b)", linter)
  expect_no_lint("x |> qnorm(1 - p)", linter)
})

test_that("pipe placeholders are not parsed as standalone expressions", {
  skip_unless_r(">= 4.2.0")
  expect_no_lint("x |> log(x = _)", numerical_stability_linter())
  expect_no_lint("x |> qnorm(p = _)", numerical_stability_linter())
  expect_lint("log(1 + (x |> log(x = _)))", "log1p", numerical_stability_linter())
})

test_that("a multiline block still allows lints on nested expressions", {
  expect_no_lint("log(1 + { y <- x; y })", numerical_stability_linter())
  expect_lint(
    trim_some("
      log(1 + {
        y <- x
        exp(y) - 1
      })
    "),
    list("expm1", line_number = 3L),
    numerical_stability_linter()
  )
})

test_that("linting never evaluates input expressions", {
  linter <- numerical_stability_linter()
  expect_lint("log(1 + stop('must not run'))", "log1p", linter)
  expect_lint("exp(stop('must not run')) - 1", "expm1", linter)
  expect_lint("log(1 + f(, y))", "log1p", linter)
  expect_lint("log(dnorm(stop('must not run')))", "log = TRUE", linter)
  expect_no_lint("log(dnorm(x, log = stop('must not run')))", linter)
})

patrick::with_parameters_test_that(
  "suggested expressions remain useful at numerical extremes",
  {
    lint_message <- lint(text = case$code, linters = numerical_stability_linter())[[1L]]$message
    replacement <- sub("^Use (.*) for better numerical stability\\.$", "\\1", lint_message)
    observed <- eval(str2lang(replacement), envir = list2env(case$values))
    expect_identical(observed, case$expected)
    expect_true(is.finite(observed))
  },
  .test_name = c(
    "log1p", "expm1", "plogis", "upper tail", "log probability", "log density", "lbeta",
    "small probability", "near-one probability"
  ),
  case = list(
    list(code = "log(1 + x)", values = list(x = 1e-20), expected = log1p(1e-20)),
    list(code = "exp(x) - 1", values = list(x = 1e-20), expected = expm1(1e-20)),
    list(code = "exp(x) / (1 + exp(x))", values = list(x = 1000.0), expected = 1.0),
    list(code = "1 - pnorm(x)", values = list(x = 10.0), expected = pnorm(10.0, lower.tail = FALSE)),
    list(code = "log(pnorm(x))", values = list(x = -40.0), expected = pnorm(-40.0, log.p = TRUE)),
    list(code = "log(dnorm(x))", values = list(x = 50.0), expected = dnorm(50.0, log = TRUE)),
    list(code = "log(beta(a, b))", values = list(a = 1000.0, b = 1000.0), expected = lbeta(1000.0, 1000.0)),
    list(code = "qnorm(1 - p)", values = list(p = 1e-20), expected = qnorm(1e-20, lower.tail = FALSE)),
    list(
      code = "qnorm(1 - 0.99999999999999967)",
      values = list(),
      expected = qnorm(0.99999999999999967, lower.tail = FALSE)
    )
  )
)
