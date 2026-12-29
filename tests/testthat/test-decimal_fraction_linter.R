test_that("decimal_fraction_linter flags decimal fraction multipliers/divisors", {
  linter <- decimal_fraction_linter()

  expect_lint(
    "as.integer(x * 0.1)",
    rex::rex("Use", anything, "as.integer", anything, "/", anything, "10L", anything, "avoid floating-point rounding"),
    linter
  )
  expect_lint(
    "as.integer(x * 3.2)",
    rex::rex(
      "Use", anything, "as.integer", anything, "16", anything, "/ 5L", anything, "avoid floating-point rounding"
    ),
    linter
  )
  expect_lint(
    "as.integer(x * 0.14)",
    rex::rex(
      "Use", anything, "as.integer", anything, "7", anything, "/ 50L", anything, "avoid floating-point rounding"
    ),
    linter
  )
  expect_lint(
    "as.integer(x * -0.14)",
    rex::rex(
      "Use", anything, "as.integer", anything, "-7", anything, "/ 50L", anything, "avoid floating-point rounding"
    ),
    linter
  )
  expect_lint(
    "as.integer(x * 7.001)",
    rex::rex("as.integer", anything, "7001", anything, "/", anything, "1000L"),
    linter
  )
  expect_lint(
    "as.integer(x / 0.13)",
    rex::rex(
      "Use", anything, "as.integer", anything, "100", anything, "/ 13L", anything, "avoid floating-point rounding"
    ),
    linter
  )
  expect_lint(
    "as.integer(x * 365.2501)",
    rex::rex("as.integer", anything, "3652501", anything, "/", anything, "10000L"),
    linter
  )
  expect_lint(
    "ceiling(x * 3.2)",
    rex::rex(
      "Use", anything, "ceiling", anything, "16", anything, "/ 5L",
      anything, "avoid floating-point rounding"
    ),
    linter
  )
  expect_lint(
    "floor(x / 0.13)",
    rex::rex("Use", anything, "floor", anything, "100", anything, "/ 13L", anything, "avoid floating-point rounding"),
    linter
  )
  expect_lint(
    "trunc(x * 0.14)",
    rex::rex("Use", anything, "trunc", anything, "7", anything, "/ 50L", anything, "avoid floating-point rounding"),
    linter
  )
})

test_that("decimal_fraction_linter flags negative exponent fractional literals", {
  linter <- decimal_fraction_linter()

  expect_lint(
    "as.integer(x * 3e-5)",
    rex::rex(
      "Use", anything, "as.integer", anything, "3", anything, "/ 100000L", anything, "avoid floating-point rounding"
    ),
    linter
  )
  expect_lint(
    "as.integer(x * 1e-3)",
    rex::rex("Use", anything, "as.integer", anything, "/ 1000L", anything, "avoid floating-point rounding"),
    linter
  )
})

test_that("decimal_fraction_linter skips integer-like multipliers/divisors", {
  linter <- decimal_fraction_linter()

  expect_no_lint("as.integer(x * 365)", linter)
  expect_no_lint("as.integer(x * 3.0)", linter)
  expect_no_lint("as.integer(0.125 * x)", linter)
  expect_no_lint("as.integer(x * 1.25)", linter)
  expect_no_lint("as.integer(x * 3)", linter)
  expect_no_lint("as.integer(x * 3L)", linter)
  expect_no_lint("as.integer(x * 365.0)", linter)
  expect_no_lint("as.integer(x * 365.25)", linter)
  expect_no_lint("as.integer(365.25 * x)", linter)
  expect_no_lint("as.integer((x + y) * 365.25)", linter)
  expect_no_lint("ceiling(x * 365.25)", linter)
  expect_no_lint("as.integer(x * 12.25)", linter)
  expect_no_lint("as.integer(x * 1e3)", linter)
  expect_no_lint("as.integer(x * 3.2e2)", linter)
  expect_no_lint("as.integer(x * NaN)", linter)
  expect_no_lint("as.integer(x * Inf)", linter)
  expect_no_lint("as.integer(x / 0.5)", linter)
  expect_no_lint("as.integer(x / Inf)", linter)
  expect_no_lint("as.integer(0.13 / x)", linter)
  expect_no_lint("as.numeric(x * 365.25)", linter)
  expect_no_lint("as.integer(x / 0.25)", linter)
  expect_no_lint("as.integer(1.25 * x)", linter)
})

test_that("decimal_fraction_linter normalizes the exponent and trailing zeros", {
  linter <- decimal_fraction_linter()

  expect_lint("as.integer(x * 1.23e1)", rex::rex("Use as.integer((x * 123.0) / 10L)"), linter)
  expect_lint("as.integer(x * 1.2300e0)", rex::rex("Use as.integer((x * 123.0) / 100L)"), linter)
  expect_lint("ceiling(x / .02)", rex::rex("Use ceiling(x * 50.0)"), linter)
  expect_no_lint("floor(x * 0e-3)", linter)
})

test_that("decimal_fraction_linter only suggests fractions within the integer range", {
  linter <- decimal_fraction_linter()

  expect_lint("floor(x * 1e-9)", rex::rex("Use floor(x / 1000000000L)"), linter)
  expect_no_lint("floor(x * 1e-10)", linter)
  expect_no_lint("floor(x * 0.3333333333)", linter)

  expect_lint("trunc(x * 214748364.7)", rex::rex("Use trunc((x * 2147483647.0) / 10L)"), linter)
  expect_no_lint("trunc(x * 214748364.8)", linter)
})

test_that("decimal_fraction_linter skips expressions without a single decimal factor", {
  linter <- decimal_fraction_linter()

  expect_no_lint("as.integer(3 * 0.1)", linter)
  expect_no_lint("floor(0.3 / 0.1)", linter)
  expect_no_lint("floor(x * abs(0.1))", linter)
  expect_no_lint("trunc(x * (y + 0.1))", linter)
  expect_no_lint("as.integer(x * 0.1i)", linter)
  expect_no_lint("as.integer(x * 0x1.2p1)", linter)
})

test_that("decimal_fraction_linter uses only the sign of the decimal factor", {
  linter <- decimal_fraction_linter()

  expect_lint("-trunc(y / 0.2)", rex::rex("Use trunc(y * 5.0)"), linter)
  expect_lint("floor(x / (-(0.2)))", rex::rex("Use floor(x * -5.0)"), linter)
  expect_lint("ceiling((+0.14) * x)", rex::rex("Use ceiling((x * 7.0) / 50L)"), linter)
})

test_that("decimal_fraction_linter keeps suggestions aligned when skipping calls", {
  expect_lint(
    trim_some("
      c(
        floor(2 * 0.1),
        trunc(x / 0.2),
        ceiling(z * 0.5),
        as.integer(-0.14 * y)
      )
    "),
    list(
      list(rex::rex("Use trunc(x * 5.0)"), line_number = 3L, column_number = 13L, ranges = list(c(13L, 15L))),
      list(
        rex::rex("Use as.integer((y * -7.0) / 50L)"),
        line_number = 5L,
        column_number = 15L,
        ranges = list(c(15L, 18L))
      )
    ),
    decimal_fraction_linter()
  )
})

test_that("decimal_fraction_linter lint ranges start at decimal literal", {
  linter <- decimal_fraction_linter()

  expect_lint(
    "as.integer(x * 0.14)",
    list(
      rex::rex("Use", anything, "7", anything, "/ 50L", anything, "avoid floating-point rounding"),
      line_number = 1L,
      column_number = 16L,
      ranges = list(c(16L, 19L))
    ),
    linter
  )
  expect_lint(
    "as.integer(x / 0.13)",
    list(
      rex::rex("Use", anything, "100", anything, "/ 13L", anything, "avoid floating-point rounding"),
      line_number = 1L,
      column_number = 16L,
      ranges = list(c(16L, 19L))
    ),
    linter
  )
})

test_that("decimal_fraction_linter points to the literal in a multiline call", {
  expect_lint(
    trim_some("
      floor(
        x * 0.3
      )
    "),
    list(rex::rex("Use floor((x * 3.0) / 10L)"), line_number = 2L, column_number = 7L, ranges = list(c(7L, 9L))),
    decimal_fraction_linter()
  )
})

test_that("decimal_fraction_linter keeps valid expressions and skips unsupported calls", {
  linter <- decimal_fraction_linter()
  expect_lint(
    "trunc((if (flag) x else y) * 0.1)",
    rex::rex("Use trunc((if (flag) x else y) / 10L)"),
    linter
  )
  expect_no_lint("trunc(x * 0.1, units = 'secs')", linter)
  expect_no_lint(
    trim_some("
      floor({
        x <- y
        x
      } * 0.3)
    "),
    linter
  )
})

test_that("decimal_fraction_linter suggestions avoid integer overflow", {
  x <- 1000000000L
  lints <- expect_lint(
    "floor(x * 0.3)",
    rex::rex("Use floor((x * 3.0) / 10L) to avoid floating-point rounding."),
    decimal_fraction_linter()
  )
  msg <- lints[[1L]]$message
  replacement <- sub("^Use (.*) to avoid floating-point rounding[.]$", "\\1", msg)
  expect_identical(eval(str2lang(replacement)), 300000000.0)
})

test_that("decimal_fraction_linter only checks base rounding calls", {
  linter <- decimal_fraction_linter()

  expect_lint("base::floor(x * 0.1)", rex::rex("Use base::floor(x / 10L)"), linter)
  expect_no_lint("obj$floor(x * 0.1)", linter)
  expect_no_lint("obj@floor(x * 0.1)", linter)
  expect_no_lint("other::floor(x * 0.1)", linter)
  expect_no_lint("other:::floor(x * 0.1)", linter)
  expect_no_lint("x |> floor(y * 0.1)", linter)
})

test_that("decimal_fraction_linter checks direct operands and unwraps the rounding argument", {
  linter <- decimal_fraction_linter()

  expect_lint("as.integer(x[1] * 0.1)", rex::rex("Use as.integer(x[1] / 10L)"), linter)
  expect_lint("as.integer(x^2 * 0.14)", rex::rex("Use as.integer((x^2 * 7.0) / 50L)"), linter)
  expect_lint(
    "as.integer(sum(x, na.rm = TRUE) * 0.1)",
    rex::rex("Use as.integer(sum(x, na.rm = TRUE) / 10L)"),
    linter
  )
  expect_lint("as.integer((x * 0.1))", rex::rex("Use as.integer(x / 10L)"), linter)
  expect_lint("(x * 0.1) |> floor()", rex::rex("Use floor(x / 10L)"), linter)
  expect_lint("(x * 0.1) %>% floor()", rex::rex("Use floor(x / 10L)"), linter)
  expect_no_lint("floor(x * 0.1 + y)", linter)
  expect_no_lint("floor(x / (y * 0.1))", linter)
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("
      ceiling(x * 0.14)
      floor(x * 0.5)
      floor(y / 0.2)
      (z * 0.1) |> floor()
    "),
    list(
      list(
        rex::rex("Use ceiling((x * 7.0) / 50L)"),
        line_number = 1L,
        column_number = 13L,
        ranges = list(c(13L, 16L))
      ),
      list(rex::rex("Use floor(y * 5.0)"), line_number = 3L, column_number = 11L, ranges = list(c(11L, 13L))),
      list(rex::rex("Use floor(z / 10L)"), line_number = 4L, column_number = 6L, ranges = list(c(6L, 8L)))
    ),
    decimal_fraction_linter()
  )
})
