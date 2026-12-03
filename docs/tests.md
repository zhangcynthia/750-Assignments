## Test Summary

All tests are in `tests/testthat/` and are run with `devtools::test()`.

### Strategy
- Each function is tested on small examples whose answers can be checked by hand.
- Also include the examples given in the assignment.
- Derivatives are compared with values worked out from the usual calculus rules.
- Different modes of differentiation are tested against each other.


### test-algebra.R
- The numeric semiring is checked for its two units and its addition and multiplication.
- The dual semiring is checked for its units, for addition and multiplication of two dual numbers, and for dx squared being zero
- `map_dual` is checked to apply a function to both the primal and the tangent.
- The dictionary module is checked to add two gradients by name, to scale a gradient, and to give a one-hot delta.
- `elementaryFn` is checked to return the correct value and derivative for exp, log, and the reciprocal.


### test-expressions.R
- `eval_expr` is checked on the assignment example, which evaluates to -22, and on the zero and one nodes, which should map to the units of the semiring.
- Evaluating in the expression semiring, with each variable mapped to itself, is checked to rebuild the original tree.
- `scalarEval` is checked on an expression with a constant and the exp function.


### test-autodiff.R
- `forwardAD1` is checked on the assignment example to give the value -22 and the partial derivatives -11, -2, and 22.
- `symbolicD1` is checked to produce the same expression trees as `deriv_expr`.
- `forwardAD1` is checked to agree with evaluating the result of `symbolicD1`, which is the identity in Question 4.
- `forwardAD1s` is checked to give the whole gradient of the assignment example in one pass.
- `reverseAD1s` is checked on the reverse mode example xy + yz from the assignment, where the gradient is (y, x + z, y).
- `reverseADm` is checked on x sin(y) + 3 log(z), an expression with a constant and two unary functions.
- `abstractAD` is checked to give the same gradient with the forward dictionary module and with `reverseADm`.
