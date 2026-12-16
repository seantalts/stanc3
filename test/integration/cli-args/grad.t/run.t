@grad(vg) gives a scalar function f its value and its partial derivatives
from one function vg, which returns them as a tuple. f has no body in the
source; its body is `return vg(...).1;`.

  $ stanc good.stan

The annotation reaches the MIR in fdannotations, with the body
  $ stanc --debug-mir good.stan | grep -o "(name grad) (args ([a-z_]*))"
  (name grad) (args (sq_vg))
  (name grad) (args (dot_vg))
  (name grad) (args (my_normal_vg))
  (name grad) (args (checked_vg))
  $ stanc --debug-mir-pretty good.stan | sed -n '/^  real sq(/,/^  }/p'
    real sq(real x) {
      {
        return sq_vg(x).1;
      }
    }

The C++ backend differentiates that body as usual
  $ stanc --print-cpp good.stan | grep "std::get<0>(sq_vg(x"
      return std::get<0>(sq_vg(x, pstream__));

The canonical form keeps the declaration without a body
  $ stanc --print-canonical inline.stan | sed -n '/@grad/,/;/p'
    @grad(f_vg) real f(real x);
    real g(real x) {
      return x ^ 2;

It works with --stdlib
  $ stanc --stdlib --debug-mir good.stan | grep -o "(name grad) (args ([a-z_]*))"
  (name grad) (args (sq_vg))
  (name grad) (args (dot_vg))
  (name grad) (args (my_normal_vg))
  (name grad) (args (checked_vg))

The optimizer inlines neither f nor vg, so f's calls stay calls and its body still calls vg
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
  $ stanc --O1 --debug-optimized-mir-pretty inline.stan | sed -n '/^  real f(/,/^  }/p'
    real f(real x) {
      {
        return f_vg(x).1;
      }
    }

Errors in the annotation
  $ stanc duplicate.stan
  error: A function can have at most one "@grad" annotation.
      ┌─ duplicate.stan:3:15
    2 │    tuple(real, real) f_vg(real x) { return (x, 1); }
    3 │    @grad(f_vg) @grad(f_vg)
      │    ----------- ^^^^^^^^^^^ A function can have at most one "@grad" annotation.
      │    │
      │    First @grad annotation here.
    4 │    real f(real x);
  [1]
  $ stanc not_identifier.stan
  error: The argument of "@grad" must be the name of a function, but found "3".
      ┌─ not_identifier.stan:2:3
    1 │  functions {
    2 │    @grad(3)
      │    ^^^^^^^^ The argument of "@grad" must be the name of a function, but found "3".
    3 │    real f(real x);
  [1]
  $ stanc no_args.stan
  error: "@grad" takes exactly one argument, the name of the function that returns the value and the partial derivatives, but 0 were supplied.
      ┌─ no_args.stan:2:3
    1 │  functions {
    2 │    @grad()
      │    ^^^^^^^ "@grad" takes exactly one argument, the name of the function that returns the value and the partial derivatives, but 0 were supplied.
    3 │    real f(real x);
  [1]
  $ stanc two_args.stan
  error: "@grad" takes exactly one argument, the name of the function that returns the value and the partial derivatives, but 2 were supplied.
      ┌─ two_args.stan:3:3
    2 │    tuple(real, real) f_val(real x) { return (x, 1); }
    3 │    @grad(f_val, f_val)
      │    ^^^^^^^^^^^^^^^^^^^ "@grad" takes exactly one argument, the name of the function that returns the value and the partial derivatives, but 2 were supplied.
    4 │    real f(real x);
  [1]
  $ stanc with_vjp.stan
  error: A function cannot have both a "@grad" and a "@vjp" annotation.
      ┌─ with_vjp.stan:4:15
    3 │    real f_vjp(real x, real y, real dy) { return dy; }
    4 │    @vjp(f_vjp) @grad(f_vg)
      │    ----------- ^^^^^^^^^^^ A function cannot have both a "@grad" and a "@vjp" annotation.
      │    │
      │    The @vjp annotation is here.
    5 │    real f(real x);
  [1]
  $ stanc with_body.stan
  error: A function with a "@grad" annotation cannot have a body.
      ┌─ with_body.stan:3:3
    2 │    tuple(real, real) f_vg(real x) { return (x, 1); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ A function with a "@grad" annotation cannot have a body.
    4 │    real f(real x) { return x; }
      = Declare the function without a body, for example "@grad(f_vg) real f(real x);". Its value is the first element of the tuple that the @grad function returns.
  [1]
  $ stanc lp.stan
  error: "@grad" cannot be used on "f_lp", because it can change the target with "target +=".
      ┌─ lp.stan:3:3
    2 │    tuple(real, real) f_vg(real x) { return (x, 1); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ "@grad" cannot be used on "f_lp", because it can change the target with "target +=".
    4 │    real f_lp(real x);
  [1]
  $ stanc rng.stan
  error: "@grad" cannot be used on "f_rng", because it draws random numbers, which have no gradient.
      ┌─ rng.stan:3:3
    2 │    tuple(real, real) f_vg(real x) { return (x, 1); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ "@grad" cannot be used on "f_rng", because it draws random numbers, which have no gradient.
    4 │    real f_rng(real x);
  [1]
  $ stanc vector_return.stan
  error: "@grad" requires a function that returns real, but this function returns vector.
      ┌─ vector_return.stan:3:3
    2 │    tuple(real, real) f_vg(real x) { return (x, 1); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ "@grad" requires a function that returns real, but this function returns vector.
    4 │    vector f(real x);
  [1]
  $ stanc data_only.stan
  error: "@grad" requires a function with at least one differentiable (non-data, non-integer) argument.
      ┌─ data_only.stan:3:3
    2 │    tuple(real, real) f_vg(data real x) { return (x, 1); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ "@grad" requires a function with at least one differentiable (non-data, non-integer) argument.
    4 │    real f(data real x);
  [1]
  $ stanc complex_arg.stan
  error: "@grad" supports arguments of type real, vector, row_vector, matrix or arrays of them, and int types, but argument "z" has type complex.
      ┌─ complex_arg.stan:3:3
    2 │    tuple(real, complex) f_vg(complex z) { return (get_real(z), 1); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ "@grad" supports arguments of type real, vector, row_vector, matrix or arrays of them, and int types, but argument 
      │                "z" has type complex.
    4 │    real f(complex z);
  [1]
  $ stanc missing.stan
  error: Function "f_vg" for "@grad" is not defined.
      ┌─ missing.stan:2:3
    1 │  functions {
    2 │    @grad(f_vg)
      │    ^^^^^^^^^^^ Function "f_vg" for "@grad" is not defined.
    3 │    real f(real x);
  [1]
  $ stanc stanmath.stan
  error: Function "exp" for "@grad" must be a user-defined function.
      ┌─ stanmath.stan:2:3
    1 │  functions {
    2 │    @grad(exp)
      │    ^^^^^^^^^^ Function "exp" for "@grad" must be a user-defined function.
    3 │    real f(real x);
  [1]
  $ stanc suffix.stan
  error: Function "f_vg_lp" for "@grad" must be a plain function, without a suffix such as _lp, _rng, _lpdf or _jacobian.
      ┌─ suffix.stan:3:3
    2 │    tuple(real, real) f_vg_lp(real x) { return (x, 1); }
    3 │    @grad(f_vg_lp)
      │    ^^^^^^^^^^^^^^ Function "f_vg_lp" for "@grad" must be a plain function, without a suffix such as _lp, _rng, _lpdf or _jacobian.
    4 │    real f(real x);
  [1]
  $ stanc wrong_args.stan
  error: No overload of "f_vg" has the arguments that "@grad" expects: (real).
      ┌─ wrong_args.stan:3:3
    2 │    tuple(real, real) f_vg(real x, real y) { return (x, 1); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ No overload of "f_vg" has the arguments that "@grad" expects:
      │                (real).
    4 │    real f(real x);
  [1]
  $ stanc data_mismatch.stan
  error: No overload of "f_vg" has the arguments that "@grad" expects: (real).
      ┌─ data_mismatch.stan:3:3
    2 │    tuple(real, real) f_vg(data real x) { return (x, 1); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ No overload of "f_vg" has the arguments that "@grad" expects:
      │                (real).
    4 │    real f(real x);
  [1]
  $ stanc wrong_return.stan
  error: Function "f_vg" for "@grad" must return tuple(real, real) but it returns tuple(real, real, real).
      ┌─ wrong_return.stan:3:3
    2 │    tuple(real, real, real) f_vg(real x) { return (x, 1, 2); }
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ Function "f_vg" for "@grad" must return tuple(real, real) but it returns tuple(
      │                real, real, real).
    4 │    real f(real x);
      = The first element is the value, followed by the partial derivative with respect to each argument that is neither data nor an integer type, in order.
  [1]
  $ stanc forward_decl_vg.stan
  error: Function "f_vg" for "@grad" must be defined in Stan, with a body.
      ┌─ forward_decl_vg.stan:3:3
    2 │    tuple(real, real) f_vg(real x);
    3 │    @grad(f_vg)
      │    ^^^^^^^^^^^ Function "f_vg" for "@grad" must be defined in Stan, with a body.
    4 │    real f(real x);
  [1]
  $ stanc vg_has_vjp.stan
  error: Function "f_vg" for "@grad" cannot have a "@vjp" annotation itself.
      ┌─ vg_has_vjp.stan:5:3
    4 │    tuple(real, real) f_vg(real x) { return (x, 1); }
    5 │    @grad(f_vg)
      │    ^^^^^^^^^^^ Function "f_vg" for "@grad" cannot have a "@vjp" annotation itself.
    6 │    real f(real x);
  [1]

A data argument gets no partial derivative
  $ stanc data_partial.stan
