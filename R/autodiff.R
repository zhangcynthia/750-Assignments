#' @include algebra.R expressions.R
#' @importFrom S7 new_generic method method<- S7_dispatch
NULL

# Task 1: symbolic differentiation and forward mode AD
#' Kronecker delta of two variables in a semiring
#' @export
delta_pair <- function(sr, x, y) {
  if (x == y) one(sr) else zero(sr)
}

#' Expression and its derivative with respect to variable x
#' @export
deriv_expr <- new_generic("deriv_expr", "e", function(e, x) S7_dispatch())

method(deriv_expr, Var) <- function(e, x) {
  list(e, delta_pair(ExprSemiring(), x, e@name))
}

method(deriv_expr, Zero) <- function(e, x) {
  list(Zero(), Zero())
}

method(deriv_expr, One) <- function(e, x) {
  list(One(), Zero())
}

method(deriv_expr, Plus) <- function(e, x) {
  d1 <- deriv_expr(e@left, x)
  d2 <- deriv_expr(e@right, x)
  list(
    Plus(left = d1[[1]], right = d2[[1]]),
    Plus(left = d1[[2]], right = d2[[2]])
  )
}

method(deriv_expr, Times) <- function(e, x) {
  d1 <- deriv_expr(e@left, x)
  d2 <- deriv_expr(e@right, x)
  f1 <- d1[[1]]
  de1 <- d1[[2]]
  f2 <- d2[[1]]
  de2 <- d2[[2]]
  list(
    Times(left = f1, right = f2),
    Plus(left = Times(left = f2, right = de1), right = Times(left = f1, right = de2))
  )
}

#' Symbolic derivative with respect to x, as a Dual of expressions
#' @export
symbolicD1 <- function(x, e) {
  es <- ExprSemiring()
  gen <- function(y) Dual(primal = Var(name = y), tangent = delta_pair(es, x, y))
  eval_expr(e, DualSemiring(base = es), gen)
}

#' Forward mode AD with respect to x, as a Dual in semiring sr
#' @export
forwardAD1 <- function(sr, valueOf, x, e) {
  gen <- function(y) Dual(primal = valueOf(y), tangent = delta_pair(sr, x, y))
  eval_expr(e, DualSemiring(base = sr), gen)
}

# Task 2: abstract AD with Nagata numbers, sparse forward mode
#' Abstract AD: evaluate with Nagata numbers whose tangents live in module m
#' @export
abstractAD1 <- function(m, valueOf, e) {
  gen <- function(y) Nagata(primal = valueOf(y), tangent = delta(m, y))
  eval_expr(e, NagataSemiring(module = m), gen)
}

#' Forward mode AD giving the sparse gradient as a named list
#' @export
forwardAD1s <- function(sr, valueOf, e) {
  abstractAD1(DictModule(scalar = sr), valueOf, e)
}

# Task 3: reverse mode AD
#' Reverse mode AD: the tangent is a function of the output seed
#' @export
reverseAD1s <- function(sr, valueOf, e) {
  m <- LinearModule(scalar = sr, inner = DictModule(scalar = sr))
  abstractAD1(m, valueOf, e)
}

# Task 4: extended language, generic AD, reverse mode with a gradient map
#' Apply a unary function to a Nagata number using the chain rule
#' @export
nunaryWith <- function(m, fn, x) {
  r <- elementaryFn(m@scalar, fn, x@primal)
  Nagata(primal = r[[1]], tangent = module_scale(m, r[[2]], x@tangent))
}

#' Algebra on Nagata numbers with tangents in module m
#' @export
nagataAlgebra <- function(m, embed, valueOf) {
  ExprAlgebra(
    semiring = NagataSemiring(module = m),
    constantA = function(c) Nagata(primal = embed(c), tangent = module_zero(m)),
    valueOfA = function(v) Nagata(primal = valueOf(v), tangent = delta(m, v)),
    unaryA = function(fn, x) nunaryWith(m, fn, x)
  )
}

#' Generic AD on extended expressions
#' @export
abstractAD <- function(m, embed, valueOf, e) {
  foldExpr(e, nagataAlgebra(m, embed, valueOf))
}

#' Reverse mode AD collecting the gradient in a named list
#' @export
reverseADm <- function(sr, embed, valueOf, e) {
  r <- abstractAD(ReverseModule(scalar = sr), embed, valueOf, e)
  list(r@primal, r@tangent(one(sr), list()))
}
