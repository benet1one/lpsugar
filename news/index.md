# Changelog

## lpsugar 0.35.0

### Breaking Changes

- The `$A` field of variables is now an atomic vector instead of a
  single column matrix.

### Performance Improvements

- Minor performance improvements.

## lpsugar 0.34.2

### Bug Fixes

- Operations with `NULL` or length 0 objects no longer throw an internal
  error, but a helpful error indicating what the problem is.

### Improvements

- Better error handling for operations with `NA/NaN/NULL` values.

## lpsugar 0.34.1

### Improvements

- No longer suggesting to load a ROI plugin when it is not installed.

## lpsugar 0.34.0

### Potentially Breaking Changes

- [`lp_solve()`](https://benet1one.github.io/lpsugar/reference/lp_solve.md)
  now automatically selects the solver when unspecified, and shows a
  message indicating which one was chosen. It prioritizes faster and
  more suitable solvers. For instance, it will choose a linear solver
  over a general nonlinear solver when possible.

- [`lpsugar_applicable_solvers()`](https://benet1one.github.io/lpsugar/reference/lpsugar_applicable_solvers.md)
  now returns the solvers in a different order, from more suitable to
  less suitable.

### Bug Fixes

- Fixed
  [`lpsugar_available_solvers()`](https://benet1one.github.io/lpsugar/reference/lpsugar_applicable_solvers.md).

## lpsugar 0.33.0

### New Features

- New option to disable robust indexing for a problem’s variables. It
  can be turned off with `lp_problem(robust_index = FALSE)`.

### Performance Improvements

- Constraints are now slightly faster.

## lpsugar 0.32.1

### Performance Improvements

- Arithmetic operations with variables and constants are now
  significantly faster.
- Binding constraints is now slightly faster.

## lpsugar 0.32.0

### New Features

- It’s now possible to use
  [`abs()`](https://rdrr.io/r/base/MathFun.html) on the lesser side of
  an inequality constraint.

### Documentation

- New example in vignette ‘Miscellaneous Examples’.
- Improved linear regression in vignette ‘Regression’ by using
  [`abs()`](https://rdrr.io/r/base/MathFun.html).
- Simplified SVM in vignette ‘Regression’ by using aliases.

### Breaking Changes

- Variable sets must now have unique elements. If any element is
  duplicated, an error will be thrown, showing the duplicated values.

## lpsugar 0.31.1

### Improvements

- When indexing variables, errors messages are now more helpful.
- Variables have cleaner dimnames. When defining a variable such as
  `x[1:5, b]`, the name of the first dimension is now empty instead of
  being `"1:5"`.

### Performance Improvements

- The `for` notation for defining constraints is now slightly faster.

### Bug Fixes

- Scalar variables no longer have `"n_variables"` as a name.

## lpsugar 0.31.0

### Bug Fixes

- Constraints no longer use a common environment, so they are now
  completely independent.

### Performance Improvements

- Indexing variables is now faster.

### Breaking Changes

- Class has been renamed to for better traceability.
- The variable coefficient fields (Q, L, and A) are now class instead of

## lpsugar 0.30.5

### Improvements

- Long variables and aliases are no longer printed on the solution.

## lpsugar 0.30.4

### Improvements

- Output of operations is now more consistent, with the correct
  dimensions and names.
- Added classes to some errors.

### Documentation

- Documented print methods for constraints and aliases.

### Bug Fixes

- Fixed rare bugs with quadratic variables.

## lpsugar 0.30.3

### New Features

- [`parameter()`](https://benet1one.github.io/lpsugar/reference/parameter.md)
  can now create arrays of 3 or more dimensions, but only when the data
  is a scalar. The result will be an array where every value is that
  scalar.

### Bug Fixes

- Fixed bug with quadratic part of aliases not updating when adding a
  new variable.

## lpsugar 0.30.2

### Improvements

- New error when an operation produces NA or NaN values within an
  `<lp_problem>`.

## lpsugar 0.30.1

### Improvements

- [`lp_find_feasible()`](https://benet1one.github.io/lpsugar/reference/lp_solve.md)
  now has the same arguments as
  [`lp_solve()`](https://benet1one.github.io/lpsugar/reference/lp_solve.md).

## lpsugar 0.30.0

### New Features

- New function
  [`solver_control_args()`](https://benet1one.github.io/lpsugar/reference/solver_control_args.md)
  for displaying names of solver hyperparameters.
- [`constraint_summary()`](https://benet1one.github.io/lpsugar/reference/solution_summary.md)
  now returns `$dual` value (shadow cost) if the solver supports it.

## lpsugar 0.29.1

### Bug Fixes

- Fixed bug with indexing variables with missing dimensions.

## lpsugar 0.29.0

### Breaking Changes

- [`sum_over()`](https://benet1one.github.io/lpsugar/reference/sum_over.md)
  now uses a different syntax, where the first element is the expression
  to sum and the rest of the arguments are indices and filters.

### Bug Fixes

- Fixed bug with
  [`nonlinear()`](https://benet1one.github.io/lpsugar/reference/nonlinear.md)
  when a problem had aliases.

### Performance Improvements

- Improved performance for nonlinear problems.

## lpsugar 0.28.0

### New Features

- New function
  [`lp_alias_manual()`](https://benet1one.github.io/lpsugar/reference/lp_alias_manual.md)
  which provides a much more powerful syntax for defining aliases.

## lpsugar 0.27.2

### Performance Improvements

- Improved performance when binding many linear constraints.

### Bug Fixes

- Fixed bug with indexing variables.

## lpsugar 0.27.1

### Performance Improvements

- Slightly improved performance when programatically adding constraints.

## lpsugar 0.27.0

### New Features

- New argument `fixed` in `lp_variable` allows the user to fix part of
  the variable to certain constant values.

### Performance Improvements

- Problems where many variables are fixed are now faster and lighter.

## lpsugar 0.26.2

### Bug Fixes

- Incorrect error message when dimensions of variable differ from
  dimensions of its bounds.

## lpsugar 0.26.1

### Bug Fixes

- Fixed bug with updating objective after adding a new variable.

## lpsugar 0.26.0

### Breaking Changes

- Replaced `lp_minimize_function()` with a different
  [`nonlinear()`](https://benet1one.github.io/lpsugar/reference/nonlinear.md)
  workflow.

- The `$objective` function and the `$constraints` now inherit from
  ROI’s `objective` and `constraint` classes, respectively.

## lpsugar 0.25.1

### New Features

- [`ROI::solution()`](https://rdrr.io/pkg/ROI/man/solution.html) now has
  a method for class `<lp_solution>`
- Cleaner constraint printing for constraints wrapped in curly brackets
  [`{}`](https://rdrr.io/r/base/Paren.html)

## lpsugar 0.25.0

### Breaking Changes

- Matrix Multiplication no longer drops dimensions of arguments

### New Features

- Implemented Matrix Multiplication between a quadratic variable and a
  numeric matrix

### Bug Fixes

- Matrix Multiplication transforms row vectors into column vectors

## lpsugar 0.24.0

### Breaking Changes

Notation is now more consistent with package `ROI`

- `q_coef` and `q_lhs` are now `Q`
- `coef` and `lhs` are now `L`
- `add` is now `A`

### Minor Improvements

- Added subclasses to errors
- Commented Code

## lpsugar 0.23.5

- Cleaned up code and documentation.
