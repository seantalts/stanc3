@vjp(vjp_fn) gives a function a custom pullback. It works in regular models.

  $ stanc good.stan

The annotation reaches the MIR in fdannotations
  $ stanc --debug-mir good.stan | grep -o "(name vjp) (args ([a-z_]*))"
  (name vjp) (args (std_normal_lcdf_core_vjp))
  (name vjp) (args (log_inv_logit_diff_vjp))
  (name vjp) (args (scale_vjp))
  (name vjp) (args (square_vjp))

And it works with --stdlib, on a function with a Stan Math name
  $ stanc --stdlib --debug-mir stdlib.stanfunctions | grep -o "(name vjp) (args ([a-z_]*))"
  (name vjp) (args (std_normal_lcdf_vjp))

The annotations and the pullbacks are still in the optimized MIR
  $ stanc --O1 --debug-optimized-mir good.stan | grep -o "(name vjp) (args ([a-z_]*))\|(fdname [a-z_]*_vjp)" | sort | uniq -c
     1 (fdname log_inv_logit_diff_vjp)
     1 (fdname scale_vjp)
     1 (fdname square_vjp)
     1 (fdname std_normal_lcdf_core_vjp)
     1 (name vjp) (args (log_inv_logit_diff_vjp))
     1 (name vjp) (args (scale_vjp))
     1 (name vjp) (args (square_vjp))
     1 (name vjp) (args (std_normal_lcdf_core_vjp))

The optimizer does not inline a function with @vjp, so its calls stay calls
  $ stanc --O1 --debug-optimized-mir-pretty inline.stan | sed -n '/^log_prob/,/^ *} }/p'
  log_prob {
    real x = (FnReadParam(constrain Identity)(dims())(mem_pattern AoS))__();
    {
      real inline_g_return3__;
      {
        inline_g_return3__ = (x ^ 2);
      }
      target += (f(x) + inline_g_return3__);
    } }

Errors in the annotation
  $ stanc duplicate.stan
  error: A function can have at most one "@vjp" annotation.
      ┌─ duplicate.stan:3:15
    2 │    real f_vjp(real x, real y, real dy) { return dy; }
    3 │    @vjp(f_vjp) @vjp(f_vjp)
      │    ----------- ^^^^^^^^^^^ A function can have at most one "@vjp" annotation.
      │    │
      │    First @vjp annotation here.
    4 │    real f(real x) { return x; }
  [1]
  $ stanc not_identifier.stan
  error: The argument of "@vjp" must be the name of a function, but found "3".
      ┌─ not_identifier.stan:2:3
    1 │  functions {
    2 │    @vjp(3)
      │    ^^^^^^^ The argument of "@vjp" must be the name of a function, but found "3".
    3 │    real f(real x) { return x; }
  [1]
  $ stanc no_args.stan
  error: "@vjp" takes exactly one argument, the name of the pullback function, but 0 were supplied.
      ┌─ no_args.stan:2:3
    1 │  functions {
    2 │    @vjp
      │    ^^^^ "@vjp" takes exactly one argument, the name of the pullback function, but 0 were supplied.
    3 │    real f(real x) { return x; }
  [1]
  $ stanc two_args.stan
  error: "@vjp" takes exactly one argument, the name of the pullback function, but 2 were supplied.
      ┌─ two_args.stan:3:3
    2 │    real f_vjp(real x, real y, real dy) { return dy; }
    3 │    @vjp(f_vjp, f_vjp)
      │    ^^^^^^^^^^^^^^^^^^ "@vjp" takes exactly one argument, the name of the pullback function, but 2 were supplied.
    4 │    real f(real x) { return x; }
  [1]

Errors in the annotated function
  $ stanc void.stan
  error: "@vjp" cannot be used on a void function.
      ┌─ void.stan:2:3
    1 │  functions {
    2 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ "@vjp" cannot be used on a void function.
    3 │    void f(real x) { print(x); }
  [1]
  $ stanc int_args.stan
  error: "@vjp" requires a function with at least one argument that is not an integer type.
      ┌─ int_args.stan:3:3
    2 │    real f_vjp(int n, real y, real dy) { return dy; }
    3 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ "@vjp" requires a function with at least one argument that is not an integer type.
    4 │    real f(int n) { return n; }
  [1]
  $ stanc int_return.stan
  error: "@vjp" requires a function that returns a differentiable type, but this function returns int.
      ┌─ int_return.stan:3:3
    2 │    real f_vjp(real x, int y, int dy) { return dy; }
    3 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ "@vjp" requires a function that returns a differentiable type, but this function returns int.
    4 │    int f(real x) { return 1; }
  [1]
  $ stanc forward_decl.stan
  error: "@vjp" must be on the function definition, not on a forward declaration.
      ┌─ forward_decl.stan:3:3
    2 │    real f_vjp(real x, real y, real dy) { return dy; }
    3 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ "@vjp" must be on the function definition, not on a forward declaration.
    4 │    real f(real x);
  [1]

Errors in the pullback function
  $ stanc missing.stan
  error: Pullback function "nope" for "@vjp" is not defined.
      ┌─ missing.stan:2:3
    1 │  functions {
    2 │    @vjp(nope)
      │    ^^^^^^^^^^ Pullback function "nope" for "@vjp" is not defined.
    3 │    real f(real x) { return x; }
  [1]
  $ stanc stanmath.stan
  error: Pullback function "log" for "@vjp" must be a user-defined function.
      ┌─ stanmath.stan:2:3
    1 │  functions {
    2 │    @vjp(log)
      │    ^^^^^^^^^ Pullback function "log" for "@vjp" must be a user-defined function.
    3 │    real f(real x) { return x; }
  [1]
  $ stanc wrong_args.stan
  error: No overload of "f_vjp" has the arguments that "@vjp" expects: (real, real, real). It should return real.
      ┌─ wrong_args.stan:3:3
    2 │    real f_vjp(real x, real dy) { return dy; }
    3 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ No overload of "f_vjp" has the arguments that "@vjp" expects:
      │                (real, real, real). It should return real.
    4 │    real f(real x) { return x; }
  [1]
  $ stanc wrong_return.stan
  error: Pullback function "f_vjp" for "@vjp" must return tuple(real, real) but it returns real.
      ┌─ wrong_return.stan:3:3
    2 │    real f_vjp(real a, real b, real y, real dy) { return dy; }
    3 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ Pullback function "f_vjp" for "@vjp" must return tuple(real,
      │                                                                       real) but it returns real.
    4 │    real f(real a, real b) { return a + b; }
  [1]
  $ stanc rng.stan
  error: Pullback function "f_rng" for "@vjp" must be a plain function, without a suffix such as _lp, _rng, _lpdf or _jacobian.
      ┌─ rng.stan:3:3
    2 │    real f_rng(real x, real y, real dy) { return dy; }
    3 │    @vjp(f_rng)
      │    ^^^^^^^^^^^ Pullback function "f_rng" for "@vjp" must be a plain function, without a suffix such as _lp, _rng, _lpdf or _jacobian.
    4 │    real f(real x) { return x; }
  [1]
  $ stanc lp.stan
  error: Pullback function "f_lp" for "@vjp" must be a plain function, without a suffix such as _lp, _rng, _lpdf or _jacobian.
      ┌─ lp.stan:3:3
    2 │    real f_lp(real x, real y, real dy) { return dy; }
    3 │    @vjp(f_lp)
      │    ^^^^^^^^^^ Pullback function "f_lp" for "@vjp" must be a plain function, without a suffix such as _lp, _rng, _lpdf or _jacobian.
    4 │    real f(real x) { return x; }
  [1]
  $ stanc calls_rng.stan
  error: Invalid call to random number generator.
      ┌─ calls_rng.stan:2:48
    1 │  functions {
    2 │    real f_vjp(real x, real y, real dy) { return normal_rng(x, 1) * dy; }
      │                                                 ^^^^^^^^^^^^^^^^ Random number generators
      │                                                                  are only allowed in
      │                                                                  transformed data block,
      │                                                                  generated quantities
      │                                                                  block or user-defined
      │                                                                  functions with names
      │                                                                  ending in _rng.
    3 │    @vjp(f_vjp)
  [1]
  $ stanc target.stan
  error: Target can only be accessed in the model block or in functions ending with _lp.
      ┌─ target.stan:3:5
    2 │    real f_vjp(real x, real y, real dy) {
    3 │      target += x;
      │      ^^^^^^^^^^^^ Target can only be accessed in the model block or in functions ending with _lp.
    4 │      return dy;
  [1]
  $ stanc rejects.stan
  error: Pullback function "f_vjp" for "@vjp" cannot call reject or fatal_error.
      ┌─ rejects.stan:6:3
    2 │    real f_vjp(real x, real y, real dy) {
    3 │      if (x < 0) reject("negative");
      │                 ------------------- This statement can throw an error.
    4 │      return dy;
    5 │    }
    6 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ Pullback function "f_vjp" for "@vjp" cannot call reject or fatal_error.
    7 │    real f(real x) { return x; }
      = Check the arguments in the function that calls the @vjp function, so that the reverse pass never throws.
  [1]
  $ stanc rejects_indirectly.stan
  error: Pullback function "f_vjp" for "@vjp" cannot call reject or fatal_error.
      ┌─ rejects_indirectly.stan:7:3
    2 │    real helper(real x) {
    3 │      if (x < 0) fatal_error("negative");
      │                 ------------------------ This statement can throw an error.
    4 │      return x;
    5 │    }
    6 │    real f_vjp(real x, real y, real dy) { return helper(x) * dy; }
    7 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ Pullback function "f_vjp" for "@vjp" cannot call reject or fatal_error.
    8 │    real f(real x) { return x; }
      = Check the arguments in the function that calls the @vjp function, so that the reverse pass never throws.
  [1]
  $ stanc vjp_has_vjp.stan
  error: Pullback function "f_vjp" for "@vjp" cannot have a "@vjp" annotation itself.
      ┌─ vjp_has_vjp.stan:7:3
    6 │    real f_vjp(real x, real y, real dy) { return dy; }
    7 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ Pullback function "f_vjp" for "@vjp" cannot have a "@vjp" annotation itself.
    8 │    real f(real x) { return x; }
  [1]
  $ stanc --allow-undefined undefined_vjp.stan
  error: Pullback function "f_vjp" for "@vjp" must be defined in Stan, with a body.
      ┌─ undefined_vjp.stan:3:3
    2 │    real f_vjp(real x, real y, real dy);
    3 │    @vjp(f_vjp)
      │    ^^^^^^^^^^^ Pullback function "f_vjp" for "@vjp" must be defined in Stan, with a body.
    4 │    real f(real x) { return x; }
  [1]
