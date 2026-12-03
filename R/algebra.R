#' @importFrom S7 new_class new_generic method method<- S7_dispatch class_any methods_register
NULL

#' Semiring (abstract class)
#' @export
Semiring <- new_class("Semiring", abstract = TRUE)

#' Additive unit of a semiring
#' @export
zero <- new_generic("zero", "sr", function(sr) S7_dispatch())

#' Multiplicative unit of a semiring
#' @export
one <- new_generic("one", "sr", function(sr) S7_dispatch())

#' Addition in a semiring
#' @export
plus <- new_generic("plus", "sr", function(sr, x, y) S7_dispatch())

#' Multiplication in a semiring
#' @export
times <- new_generic("times", "sr", function(sr, x, y) S7_dispatch())

#' The semiring of real numbers
#' @export
NumericSemiring <- new_class("NumericSemiring", parent = Semiring)

method(zero, NumericSemiring) <- function(sr) 0
method(one, NumericSemiring) <- function(sr) 1
method(plus, NumericSemiring) <- function(sr, x, y) x + y
method(times, NumericSemiring) <- function(sr, x, y) x * y

#' Dual numbers: a primal and a tangent
#' @export
Dual <- new_class("Dual",
                  properties = list(
                    primal = class_any,
                    tangent = class_any
                  )
                  )

#' Functor map for Dual: apply h to both components
#' @export
map_dual <- function(h, d) {
  Dual(primal = h(d@primal), tangent = h(d@tangent))
}

#' The semiring on Dual a, given a semiring on a
#' @export
DualSemiring <- new_class("DualSemiring",
                          parent = Semiring,
                          properties = list(base = Semiring)
                          )

method(zero, DualSemiring) <- function(sr) {
  Dual(primal = zero(sr@base), tangent = zero(sr@base))
}

method(one, DualSemiring) <- function(sr) {
  Dual(primal = one(sr@base), tangent = zero(sr@base))
}

method(plus, DualSemiring) <- function(sr, x, y) {
  b <- sr@base
  Dual(
    primal = plus(b, x@primal, y@primal),
    tangent = plus(b, x@tangent, y@tangent)
  )
}

method(times, DualSemiring) <- function(sr, x, y) {
  b <- sr@base
  Dual(
    primal = times(b, x@primal, y@primal),
    tangent = plus(b, times(b, y@primal, x@tangent), times(b, x@primal, y@tangent))
  )
}

.onLoad <- function(libname, pkgname) {
  methods_register()
}

#' Nagata numbers: a primal and a tangent of possibly different types
#' @export
Nagata <- new_class("Nagata",
                    properties = list(
                      primal = class_any,
                      tangent = class_any
                    )
)

#' Semimodule over a scalar semiring (abstract class)
#' @export
Module <- new_class("Module",
                    abstract = TRUE,
                    properties = list(scalar = Semiring)
)

#' Zero element of a module
#' @export
module_zero <- new_generic("module_zero", "m", function(m) S7_dispatch())

#' Addition in a module
#' @export
module_add <- new_generic("module_add", "m", function(m, a, b) S7_dispatch())

#' Scalar multiplication in a module
#' @export
module_scale <- new_generic("module_scale", "m", function(m, c, e) S7_dispatch())

#' Kronecker delta: the one-hot element for variable v
#' @export
delta <- new_generic("delta", "m", function(m, v) S7_dispatch())

#' Module of sparse gradients stored as a named list
#' @export
DictModule <- new_class("DictModule", parent = Module)

method(module_zero, DictModule) <- function(m) {
  list()
}

method(module_add, DictModule) <- function(m, a, b) {
  for (k in names(b)) {
    a[[k]] <- if (is.null(a[[k]])) b[[k]] else plus(m@scalar, a[[k]], b[[k]])
  }
  a
}

method(module_scale, DictModule) <- function(m, c, e) {
  lapply(e, function(v) times(m@scalar, c, v))
}

method(delta, DictModule) <- function(m, v) {
  structure(list(one(m@scalar)), names = v)
}

#' The semiring on Nagata d e, given a d-module e
#' @export
NagataSemiring <- new_class("NagataSemiring",
                            parent = Semiring,
                            properties = list(module = Module)
)

method(zero, NagataSemiring) <- function(sr) {
  m <- sr@module
  Nagata(primal = zero(m@scalar), tangent = module_zero(m))
}

method(one, NagataSemiring) <- function(sr) {
  m <- sr@module
  Nagata(primal = one(m@scalar), tangent = module_zero(m))
}

method(plus, NagataSemiring) <- function(sr, x, y) {
  m <- sr@module
  Nagata(
    primal = plus(m@scalar, x@primal, y@primal),
    tangent = module_add(m, x@tangent, y@tangent)
  )
}

method(times, NagataSemiring) <- function(sr, x, y) {
  m <- sr@module
  Nagata(
    primal = times(m@scalar, x@primal, y@primal),
    tangent = module_add(m, module_scale(m, x@primal, y@tangent), module_scale(m, y@primal, x@tangent))
  )
}

#' Module of linear maps from scalars into an inner module
#' Elements are functions taking a scalar seed and returning an element of the inner module.
#' @export
LinearModule <- new_class("LinearModule",
                          parent = Module,
                          properties = list(inner = Module)
)

method(module_zero, LinearModule) <- function(m) {
  function(d) module_zero(m@inner)
}

method(module_add, LinearModule) <- function(m, a, b) {
  force(a)
  force(b)
  function(d) module_add(m@inner, a(d), b(d))
}

method(module_scale, LinearModule) <- function(m, c, e) {
  force(c)
  force(e)
  function(d) e(times(m@scalar, c, d))
}

method(delta, LinearModule) <- function(m, v) {
  function(d) module_scale(m@inner, d, delta(m@inner, v))
}

#' Elementary unary function: value and derivative at x
#' @export
elementaryFn <- new_generic("elementaryFn", "sr", function(sr, fn, x) S7_dispatch())

method(elementaryFn, NumericSemiring) <- function(sr, fn, x) {
  switch(fn,
         exp = {
           y <- exp(x)
           list(y, y)
         },
         log = list(log(x), 1 / x),
         sin = list(sin(x), cos(x)),
         cos = list(cos(x), -sin(x)),
         negate = list(-x, -1),
         recip = {
           y <- 1 / x
           list(y, -y * y)
         },
         stop("unknown unary function: ", fn, call. = FALSE)
  )
}

#' Module for reverse mode: elements take a seed and a gradient and return an updated gradient
#' @export
ReverseModule <- new_class("ReverseModule", parent = Module)

method(module_zero, ReverseModule) <- function(m) {
  function(seed, gradient) gradient
}

method(module_add, ReverseModule) <- function(m, a, b) {
  force(a)
  force(b)
  function(seed, gradient) a(seed, b(seed, gradient))
}

method(module_scale, ReverseModule) <- function(m, c, e) {
  force(c)
  force(e)
  function(seed, gradient) e(times(m@scalar, c, seed), gradient)
}

method(delta, ReverseModule) <- function(m, v) {
  function(seed, gradient) {
    gradient[[v]] <- if (is.null(gradient[[v]])) seed else plus(m@scalar, gradient[[v]], seed)
    gradient
  }
}
