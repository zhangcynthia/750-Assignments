example1 <- Times(
  left = Var(name = "z"),
  right = Plus(left = Var(name = "x"),
               right = Times(left = Var(name = "x"), right = Var(name = "y")))
  )

point <- function(v) c(x = 2, y = 10, z = -1)[[v]]

test_that("eval_expr matches the assignment example", {
  expect_equal(eval_expr(example1, NumericSemiring(), point), -22)
})

test_that("eval_expr maps units to units", {
  sr <- NumericSemiring()
  expect_equal(eval_expr(Zero(), sr, point), 0)
  expect_equal(eval_expr(One(), sr, point), 1)
})

test_that("eval_expr in the expression semiring rebuilds the tree", {
  rebuilt <- eval_expr(example1, ExprSemiring(), function(v) Var(name = v))
  expect_equal(rebuilt, example1)
})

test_that("scalarEval handles constants and unary functions", {
  e <- Plus(
    left = Times(left = Var(name = "x"), right = Unary(fn = "exp", arg = Var(name = "y"))),
    right = Constant(value = 3)
  )
  values <- function(v) c(x = 2, y = 0)[[v]]
  expect_equal(scalarEval(NumericSemiring(), identity, values, e), 5)
})
