## Work Summary

### Structure
- `R/algebra.R` defines the algebraic structures: semirings, Dual and Nagata numbers, modules, and elementary functions.
- `R/expressions.R` defines the expression trees and the generic evaluators `eval_expr` and `foldExpr`.
- `R/autodiff.R` contains the differentiation methods for Tasks 1 to 4.

### Tasks
- For Task 1, I implemented Dual numbers and their semiring, the expression nodes, the evaluator `eval_expr`, the free semiring of expressions, and the functions `deriv_expr`, `symbolicD1`, and `forwardAD1`.
- For Task 2, I implemented Nagata numbers, the Nagata semiring, a module that stores sparse gradients as a named list, and the functions `abstractAD1` and `forwardAD1s`.
- For Task 3, I implemented a module whose elements are functions of a seed, and used it in `reverseAD1s` to get reverse mode.
- For Task 4, I added constant and unary nodes, elementary functions with their derivatives, the `ExprAlgebra` record, `foldExpr`, `scalarEval`, `nagataAlgebra`, `nunaryWith`, `abstractAD`, the reverse module, and `reverseADm`.
