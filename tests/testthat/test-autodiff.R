example1 <- Times(
  left = Var(name = "z"),
  right = Plus(left = Var(name = "x"),
               right = Times(left = Var(name = "x"), right = Var(name = "y")))
)

point <- function(v) c(x = 2, y = 10, z = -1)[[v]]

test_that("forwardAD1 gives the value and each partial derivative", {
  sr <- NumericSemiring()
  dx <- forwardAD1(sr, point, "x", example1)
  expect_equal(c(dx@primal, dx@tangent), c(-22, -11))
  expect_equal(forwardAD1(sr, point, "y", example1)@tangent, -2)
  expect_equal(forwardAD1(sr, point, "z", example1)@tangent, 22)
})

test_that("symbolicD1 gives the same trees as deriv_expr", {
  s <- symbolicD1("x", example1)
  d <- deriv_expr(example1, "x")
  expect_equal(s@primal, d[[1]])
  expect_equal(s@tangent, d[[2]])
})

test_that("Question 4: forwardAD1 = map (eval valueOf) . symbolicD1", {
  sr <- NumericSemiring()
  lhs <- forwardAD1(sr, point, "x", example1)
  rhs <- map_dual(function(t) eval_expr(t, sr, point), symbolicD1("x", example1))
  expect_equal(c(lhs@primal, lhs@tangent), c(rhs@primal, rhs@tangent))
})

test_that("forwardAD1s gives the value and the whole gradient", {
  r <- forwardAD1s(NumericSemiring(), point, example1)
  expect_equal(r@primal, -22)
  expect_equal(r@tangent[c("x", "y", "z")], list(x = -11, y = -2, z = 22))
})

test_that("reverseAD1s gives the gradient for the reverse mode example", {
  e <- Plus(
    left = Times(left = Var(name = "x"), right = Var(name = "y")),
    right = Times(left = Var(name = "y"), right = Var(name = "z"))
  )
  values <- function(v) c(x = 2, y = 3, z = 5)[[v]]
  r <- reverseAD1s(NumericSemiring(), values, e)
  expect_equal(r@primal, 21)
  gradient <- r@tangent(1)
  expect_equal(gradient[c("x", "y", "z")], list(x = 3, y = 7, z = 3))
})

example2 <- Plus(
  left = Times(left = Var(name = "x"), right = Unary(fn = "sin", arg = Var(name = "y"))),
  right = Times(left = Constant(value = 3), right = Unary(fn = "log", arg = Var(name = "z")))
)

values2 <- function(v) c(x = 2, y = pi / 2, z = exp(1))[[v]]

test_that("reverseADm gives the value and the gradient", {
  r <- reverseADm(NumericSemiring(), identity, values2, example2)
  expect_equal(r[[1]], 2 * sin(pi / 2) + 3 * log(exp(1)))
  expect_equal(r[[2]][c("x", "y", "z")],
               list(x = sin(pi / 2), y = 2 * cos(pi / 2), z = 3 / exp(1)))
})

test_that("abstractAD gives the same gradient in forward and reverse mode", {
  sr <- NumericSemiring()
  forward <- abstractAD(DictModule(scalar = sr), identity, values2, example2)
  reverse <- reverseADm(sr, identity, values2, example2)
  expect_equal(forward@tangent[c("x", "y", "z")], reverse[[2]][c("x", "y", "z")])
})
