test_that("numeric semiring", {
  sr <- NumericSemiring()
  expect_equal(plus(sr, 2, 3), 5)
  expect_equal(times(sr, 2, 3), 6)
  expect_equal(plus(sr, zero(sr), 7), 7)
  expect_equal(times(sr, one(sr), 7), 7)
})

test_that("dual units", {
  ds <- DualSemiring(base = NumericSemiring())
  expect_equal(c(zero(ds)@primal, zero(ds)@tangent), c(0, 0))
  expect_equal(c(one(ds)@primal, one(ds)@tangent), c(1, 0))
})

test_that("dual addition and multiplication", {
  ds <- DualSemiring(base = NumericSemiring())
  a <- Dual(primal = 2, tangent = 3)
  b <- Dual(primal = 5, tangent = 7)
  s <- plus(ds, a, b)
  p <- times(ds, a, b)
  expect_equal(c(s@primal, s@tangent), c(7, 10))
  expect_equal(c(p@primal, p@tangent), c(10, 5 * 3 + 2 * 7))
})

test_that("dx squared is zero", {
  ds <- DualSemiring(base = NumericSemiring())
  dx <- Dual(primal = 0, tangent = 1)
  sq <- times(ds, dx, dx)
  expect_equal(c(sq@primal, sq@tangent), c(0, 0))
})

test_that("dual multiplication gives the derivative of x^2", {
  ds <- DualSemiring(base = NumericSemiring())
  x <- Dual(primal = 3, tangent = 1)
  sq <- times(ds, x, x)
  expect_equal(c(sq@primal, sq@tangent), c(9, 6))
})

test_that("map_dual applies h to both parts", {
  d <- map_dual(function(v) v * 10, Dual(primal = 2, tangent = 3))
  expect_equal(c(d@primal, d@tangent), c(20, 30))
})

test_that("dict module adds, scales, and gives one-hot deltas", {
  m <- DictModule(scalar = NumericSemiring())
  a <- list(x = 1, y = 2)
  b <- list(y = 10, z = 5)
  expect_equal(module_add(m, a, b), list(x = 1, y = 12, z = 5))
  expect_equal(module_scale(m, 3, a), list(x = 3, y = 6))
  expect_equal(delta(m, "x"), list(x = 1))
})

test_that("elementaryFn gives values and derivatives", {
  sr <- NumericSemiring()
  expect_equal(elementaryFn(sr, "exp", 0), list(1, 1))
  expect_equal(elementaryFn(sr, "log", 2), list(log(2), 0.5))
  expect_equal(elementaryFn(sr, "recip", 2), list(0.5, -0.25))
})
