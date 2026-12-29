test_that("floating point comparisons are linted", {
  linter <- float_comparison_linter()
  lint_msg <- "Avoid equality comparisons with non-integer numerics"

  expect_lint("x == 3.0", lint_msg, linters = linter)
  expect_lint("3.0 == x", lint_msg, linters = linter)
  expect_lint("y == 1/10", lint_msg, linters = linter)
  expect_lint("y == -1/10", lint_msg, linters = linter)
  expect_lint("y == 1e-3", lint_msg, linters = linter)
  expect_lint("x == 3", lint_msg, linters = linter)
  expect_lint("x == c(1, y, Z)", lint_msg, linters = linter)
  expect_lint("c(1, y, Z) == x", lint_msg, linters = linter)
  expect_lint("x %in% c(1, y, Z)", lint_msg, linters = linter)
  expect_lint("c(1, y, Z) %in% x", lint_msg, linters = linter)
  expect_lint("match(x, c(1, y, Z))", lint_msg, linters = linter)
  expect_lint("match(c(1, y, Z), x)", lint_msg, linters = linter)
})

test_that("exact comparisons are checked independently of the other operand", {
  linter <- float_comparison_linter()
  lint_msg <- "Avoid equality comparisons with non-integer numerics"

  expect_lint("x != 0.1", lint_msg, linter)
  expect_lint("x %/% 2L == 3.5", lint_msg, linter)
  expect_lint("0.1 != x %/% 2L", lint_msg, linter)
  expect_no_lint("x < 0.1", linter)
  expect_no_lint("x <= 0.1", linter)
  expect_no_lint("x > 0.1", linter)
  expect_no_lint("x >= 0.1", linter)
  expect_no_lint("x != 3L", linter)
})

test_that("signs and parentheses preserve the literal or fraction", {
  linter <- float_comparison_linter()
  lint_msg <- "Avoid equality comparisons with non-integer numerics"

  expect_lint("x == +0.1", lint_msg, linter)
  expect_lint("x == (0.1)", lint_msg, linter)
  expect_lint("x == (-0.1)", lint_msg, linter)
  expect_lint("x == +(0.1)", lint_msg, linter)
  expect_lint("x == -(1 / 10)", lint_msg, linter)
  expect_lint("x == +1 / 10", lint_msg, linter)
  expect_lint("x %in% c((0.1), y)", "tolerance-based lookup", linter)
  expect_lint("match(x, +0.1)", "tolerance-based lookup", linter)
  expect_no_lint("x == (+1L)", linter)
  expect_no_lint("x == (y + 0.1)", linter)
  expect_no_lint("x == f(0.1)", linter)
})

test_that("hexadecimal digits and exponents are distinguished", {
  linter <- float_comparison_linter()
  lint_msg <- "Avoid equality comparisons with non-integer numerics"
  expect_lint("x == 0x1e", lint_msg, linter)
  expect_lint("x == 0x1p-1", lint_msg, linter)
  expect_no_lint("x == 0x1eL", linter)

  linter <- float_comparison_linter(lint_implicit_integer = FALSE)
  expect_no_lint("x == 0x1e", linter)
  expect_no_lint("x == 0X1E", linter)
  expect_lint("x == 0x1p-1", lint_msg, linter)
  expect_lint("x == 0X1P-1", lint_msg, linter)
  expect_lint("x == 0x1.8", lint_msg, linter)
  expect_lint("x == 1E-3", lint_msg, linter)
})

test_that("integer comparisons are not linted", {
  linter <- float_comparison_linter()

  expect_no_lint("x == 3L", linters = linter)
  expect_no_lint("x == -3L", linters = linter)
  expect_no_lint("x == 1e3L", linters = linter)
  expect_no_lint("x == 10%/%2", linters = linter)
  expect_no_lint("x == c(1L, y, Z)", linters = linter)
  expect_no_lint("c(1L, y, Z) == x", linters = linter)
  expect_no_lint("x %in% c(1L, y, Z)", linters = linter)
  expect_no_lint("c(1L, y, Z) %in% x", linters = linter)
  expect_no_lint("match(x, c(1L, y, Z))", linters = linter)
  expect_no_lint("match(c(1L, y, Z), x)", linters = linter)
  expect_no_lint("x == Inf", linters = linter)
  expect_no_lint("x == -Inf", linters = linter)
  expect_no_lint("x == NaN", linters = linter)
  expect_no_lint("x == TRUE", linters = linter)
  expect_no_lint("x == FALSE", linters = linter)
  expect_no_lint("match(TRUE, x)", linters = linter)
})

test_that("only unqualified and base match calls are checked", {
  linter <- float_comparison_linter()
  expect_no_lint("obj$match(x, 0.1)", linter)
  expect_no_lint("obj@match(x, 0.1)", linter)
  expect_no_lint("other::match(x, 0.1)", linter)
  expect_no_lint("other:::match(x, 0.1)", linter)
  expect_lint("match(x, 0.1)", "tolerance-based lookup", linter)
  expect_lint("base::match(x, 0.1)", "tolerance-based lookup", linter)
})

test_that("match checks only the values being compared", {
  linter <- float_comparison_linter()
  expect_no_lint("match(x, y, nomatch = 0)", linter)
  expect_no_lint("match(x, y, 0)", linter)
  expect_no_lint("match(nomatch = 0, table = y, x = x)", linter)
  expect_no_lint("match(table = y, x, 0)", linter)
  expect_no_lint("x |> match(y, 0)", linter)
  expect_no_lint("x %>% match(y, 0)", linter)
  expect_lint("0.1 |> match(x)", "tolerance-based lookup", linter)
  expect_lint("0.1 %>% match(x)", "tolerance-based lookup", linter)
  expect_lint("0.1 %>% match(x, .)", "tolerance-based lookup", linter)
  expect_no_lint("0.1 %>% match(x, y, nomatch = .)", linter)
  expect_no_lint("0.1 |> f() |> match(x)", linter)
  expect_no_lint("0.1 |> f(match(x, y))", linter)
  expect_lint("x %>% match(., c(0.1), 0)", "tolerance-based lookup", linter)
  expect_lint("x |> match(c(0.1, 0.2), 0)", "tolerance-based lookup", linter)
  expect_lint("match(nomatch = 0, x, c(0.1))", "tolerance-based lookup", linter)
  expect_lint('base::match("table" = 0.1, x = y)', "tolerance-based lookup", linter)
  expect_no_lint('match(x, "nomatch" = 0.1, table = y)', linter)
  expect_lint(
    trim_some("
      match(x, table = # lookup values
        0.1)
    "),
    "tolerance-based lookup",
    linter
  )
  expect_lint("match(tab = y, 0.1, 0)", "tolerance-based lookup", linter)
  expect_lint("x %in% c(0.1, 0.2)", "tolerance-based lookup", linter)
  expect_lint("x == 0.3", rex::rex("abs(x - y) < eps"), linter)
})

test_that("match checks the argument indicated by the native pipe placeholder", {
  skip_if(getRversion() < "4.2.0")
  linter <- float_comparison_linter()
  expect_lint("0.1 |> match(x, table = _)", "tolerance-based lookup", linter)
  expect_no_lint("0.1 |> match(x, y, nomatch = _)", linter)
})

test_that("integer literals can be ignored when configured", {
  linter <- float_comparison_linter(lint_implicit_integer = FALSE)
  lint_msg <- "Avoid equality comparisons with non-integer numerics"

  expect_no_lint("x == 3", linters = linter)
  expect_no_lint("x == c(1, y, Z)", linters = linter)
  expect_lint("x == 3.0", lint_msg, linters = linter)
  expect_lint("x == 1e-3", lint_msg, linters = linter)
  expect_lint("x == 1 / 10", lint_msg, linters = linter)
})

test_that("lint metadata points to the comparison expression", {
  linter <- float_comparison_linter()
  lint_msg <- "Avoid equality comparisons with non-integer numerics"

  expect_lint(
    "x == 3",
    list(lint_msg, line_number = 1L, column_number = 3L),
    linters = linter
  )
  expect_lint(
    "3 == x",
    list(lint_msg, line_number = 1L, column_number = 3L),
    linters = linter
  )
  expect_lint(
    "x == 1/10",
    list(lint_msg, line_number = 1L, column_number = 3L),
    linters = linter
  )
  expect_lint(
    "1/10 == x",
    list(lint_msg, line_number = 1L, column_number = 6L),
    linters = linter
  )
  expect_lint(
    "x %in% c(1, y, Z)",
    list(lint_msg, line_number = 1L, column_number = 3L),
    linters = linter
  )
  expect_lint(
    "match(x, c(1, y, Z))",
    list(lint_msg, line_number = 1L, column_number = 1L),
    linters = linter
  )
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("{
      x == 0.1
      match(y, 0.2)
      z %in% c(0.3)
    }"),
    list(
      list("Avoid equality comparisons", line_number = 2L, ranges = list(c(5L, 6L))),
      list("tolerance-based lookup", line_number = 3L, ranges = list(c(3L, 7L))),
      list("tolerance-based lookup", line_number = 4L, ranges = list(c(5L, 8L)))
    ),
    float_comparison_linter()
  )
})
