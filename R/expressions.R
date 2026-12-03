#' @include algebra.R
#' @importFrom S7 new_class new_generic method method<- S7_dispatch class_character class_any class_function
NULL

#' Expression tree (abstract parent class)
#' @export
Expr <- new_class("Expr", abstract = TRUE)

#' Variable node
#' @export
Var <- new_class("Var",
                 parent = Expr,
                 properties = list(name = class_character)
                 )

#' Zero node
#' @export
Zero <- new_class("Zero", parent = Expr)

#' One node
#' @export
One <- new_class("One", parent = Expr)

#' Addition node
#' @export
Plus <- new_class("Plus",
                  parent = Expr,
                  properties = list(left = Expr, right = Expr)
                  )

#' Multiplication node
#' @export
Times <- new_class("Times",
                   parent = Expr,
                   properties = list(left = Expr, right = Expr)
                   )

#' Evaluate an expression tree in a semiring
#' @export
eval_expr <- new_generic("eval_expr", "e", function(e, sr, valueOf) S7_dispatch())

method(eval_expr, Var) <- function(e, sr, valueOf) {
  valueOf(e@name)
}

method(eval_expr, Zero) <- function(e, sr, valueOf) {
  zero(sr)
}

method(eval_expr, One) <- function(e, sr, valueOf) {
  one(sr)
}

method(eval_expr, Plus) <- function(e, sr, valueOf) {
  plus(sr, eval_expr(e@left, sr, valueOf), eval_expr(e@right, sr, valueOf))
}

method(eval_expr, Times) <- function(e, sr, valueOf) {
  times(sr, eval_expr(e@left, sr, valueOf), eval_expr(e@right, sr, valueOf))
}

#' The free semiring of expression trees
#' @export
ExprSemiring <- new_class("ExprSemiring", parent = Semiring)

method(zero, ExprSemiring) <- function(sr) Zero()
method(one, ExprSemiring) <- function(sr) One()
method(plus, ExprSemiring) <- function(sr, x, y) Plus(left = x, right = y)
method(times, ExprSemiring) <- function(sr, x, y) Times(left = x, right = y)

#' Constant node
#' @export
Constant <- new_class("Constant",
                      parent = Expr,
                      properties = list(value = class_any)
)

#' Unary function node
#' @export
Unary <- new_class("Unary",
                   parent = Expr,
                   properties = list(fn = class_character, arg = Expr)
)

#' Algebra for evaluating extended expressions
#' @export
ExprAlgebra <- new_class("ExprAlgebra",
                         properties = list(
                           semiring = Semiring,
                           constantA = class_function,
                           valueOfA = class_function,
                           unaryA = class_function
                         )
)

#' Evaluate an extended expression tree with an ExprAlgebra
#' @export
foldExpr <- new_generic("foldExpr", "e", function(e, alg) S7_dispatch())

method(foldExpr, Var) <- function(e, alg) {
  alg@valueOfA(e@name)
}

method(foldExpr, Constant) <- function(e, alg) {
  alg@constantA(e@value)
}

method(foldExpr, Zero) <- function(e, alg) {
  zero(alg@semiring)
}

method(foldExpr, One) <- function(e, alg) {
  one(alg@semiring)
}

method(foldExpr, Plus) <- function(e, alg) {
  plus(alg@semiring, foldExpr(e@left, alg), foldExpr(e@right, alg))
}

method(foldExpr, Times) <- function(e, alg) {
  times(alg@semiring, foldExpr(e@left, alg), foldExpr(e@right, alg))
}

method(foldExpr, Unary) <- function(e, alg) {
  alg@unaryA(e@fn, foldExpr(e@arg, alg))
}

#' Algebra for ordinary evaluation in a scalar semiring
#' @export
scalarAlgebra <- function(sr, embed, valueOf) {
  ExprAlgebra(
    semiring = sr,
    constantA = embed,
    valueOfA = valueOf,
    unaryA = function(fn, x) elementaryFn(sr, fn, x)[[1]]
  )
}

#' Evaluate an extended expression in a scalar semiring
#' @export
scalarEval <- function(sr, embed, valueOf, e) {
  foldExpr(e, scalarAlgebra(sr, embed, valueOf))
}
