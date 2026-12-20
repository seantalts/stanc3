@grad marks a scalar function f that returns its value and partial derivatives
in one body via `return with_grad(v, d1, ..., dk);`. Ast_to_Mir splits out a
value-and-partials helper function and writes `return helper(...).1;` as f's
body, attaching `@grad(helper)` to f in the MIR.

  $ stanc good.stan
  $ stanc outside_with_grad.stan
  $ stanc forward_decl.stan
  warning: Functions do not need to be declared before definition; all user defined
  function names are always in scope regardless of definition order.
      ┌─ forward_decl.stan:2:8
    1 │  functions {
    2 │    real fwd(real x);
      │         ^^^ Forward declaration.
    3 │    @grad

The annotation reaches the MIR in fdannotations with synthesized unique helper names
  $ stanc --debug-mir good.stan | grep -o "(name grad) (args ([a-z_0-9]*))"
  (name grad) (args (sq_grad_0__))
  (name grad) (args (dot_grad_0__))
  (name grad) (args (my_normal_lpdf_grad_0__))
  (name grad) (args (checked_grad_0__))
  (name grad) (args (promoted_grad_0__))
  (name grad) (args (ov_grad_0__))
  (name grad) (args (ov_grad_1__))
  (name grad) (args (guarded_containers_grad_0__))
  $ stanc --debug-mir-pretty good.stan | sed -n '/^  real sq(/,/^  }/p'
    real sq(real x) {
      {
        return sq_grad_0__(x).1;
      }
    }

The C++ backend compiles the synthesized helper and differentiates f's body
  $ stanc --print-cpp good.stan | grep "std::get<0>(sq_grad_0__(x"
      return std::get<0>(sq_grad_0__(x, pstream__));

Density helpers preserve the propto__ template parameter and call-site forwarding
  $ stanc --print-cpp good.stan | grep -E "my_normal_lpdf_grad_0__<propto__>|my_normal_lpdf_grad_0__\(const" -B 15 | grep -E "bool propto__|my_normal_lpdf_grad_0__"
  template <bool propto__, typename T0__, typename T1__, typename T2__,
  my_normal_lpdf_grad_0__(const T0__& y, const T1__& mu, const T2__& sigma,
  // tuple(real, real, real, real) my_normal_lpdf_grad_0__(real, real, real)
  template <bool propto__, typename T0__, typename T1__, typename T2__,
  my_normal_lpdf_grad_0__(const T0__& y, const T1__& mu, const T2__& sigma,
               my_normal_lpdf_grad_0__<propto__>(y, mu, sigma, pstream__));

Container early returns promote by scalar type and zero arrays element-by-element
  $ stanc --print-cpp good.stan | grep -E "promote_scalar<Eigen::|promote_scalar<std::vector|grad_zero_" | head -n 5
        std::vector<Eigen::Matrix<local_scalar_t__,-1,1>> grad_zero_0__;
        stan::model::assign(grad_zero_0__, av,
          "assigning variable grad_zero_0__");
          stan::model::assign(grad_zero_0__,
            "assigning variable grad_zero_0__",

The canonical form keeps @grad and return with_grad(...)
  $ stanc --print-canonical inline.stan | sed -n '/@grad/,/}/p'
    @grad real f(real x) {
      return with_grad(x * x, 2 * x);
    }

It works with --stdlib
  $ stanc --stdlib --debug-mir good.stan | grep -o "(name grad) (args ([a-z_0-9]*))"
  (name grad) (args (sq_grad_0__))
  (name grad) (args (dot_grad_0__))
  (name grad) (args (my_normal_lpdf_grad_0__))
  (name grad) (args (checked_grad_0__))
  (name grad) (args (promoted_grad_0__))
  (name grad) (args (ov_grad_0__))
  (name grad) (args (ov_grad_1__))
  (name grad) (args (guarded_containers_grad_0__))

The optimizer inlines neither f nor its synthesized helper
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
        return f_grad_0__(x).1;
      }
    }

Errors in the annotation and with_grad
  $ stanc duplicate.stan
  error: A function can have at most one "@grad" annotation.
      ┌─ duplicate.stan:2:9
    1 │  functions {
    2 │    @grad @grad
      │    ----- ^^^^^ A function can have at most one "@grad" annotation.
      │    │
      │    First @grad annotation here.
    3 │    real f(real x) {
  [1]
  $ stanc old_syntax.stan
  error: "@grad" takes no arguments, but 1 were supplied (f_vg).
      ┌─ old_syntax.stan:2:3
    1 │  functions {
    2 │    @grad(f_vg)
      │    ^^^^^^^^^^^ "@grad" takes no arguments, but 1 were supplied (f_vg).
    3 │    real f(real x) {
      = Write "@grad" without arguments on a function with a body, and return its value and partial derivatives with "return with_grad(v, d1, ..., dk);".
  [1]
  $ stanc two_args.stan
  error: "@grad" takes no arguments, but 2 were supplied (a, b).
      ┌─ two_args.stan:2:3
    1 │  functions {
    2 │    @grad(a, b)
      │    ^^^^^^^^^^^ "@grad" takes no arguments, but 2 were supplied (a, b).
    3 │    real f(real x) {
      = Write "@grad" without arguments on a function with a body, and return its value and partial derivatives with "return with_grad(v, d1, ..., dk);".
  [1]
  $ stanc with_vjp.stan
  error: A function cannot have both a "@grad" and a "@vjp" annotation.
      ┌─ with_vjp.stan:3:15
    2 │    real f_vjp(real x, real y, real dy) { return dy; }
    3 │    @vjp(f_vjp) @grad
      │    ----------- ^^^^^ A function cannot have both a "@grad" and a "@vjp" annotation.
      │    │
      │    The @vjp annotation is here.
    4 │    real f(real x) {
  [1]
  $ stanc no_body.stan
  error: A function with a "@grad" annotation must have a body.
      ┌─ no_body.stan:2:3
    1 │  functions {
    2 │    @grad
      │    ^^^^^ A function with a "@grad" annotation must have a body.
    3 │    real f(real x);
      = Define the function with a body, for example "@grad real f(real x) { return with_grad(v, dx); }".
  [1]
  $ stanc lp.stan
  error: "@grad" cannot be used on "f_lp", because it can change the target with "target +=".
      ┌─ lp.stan:2:3
    1 │  functions {
    2 │    @grad
      │    ^^^^^ "@grad" cannot be used on "f_lp", because it can change the target with "target +=".
    3 │    real f_lp(real x) {
  [1]
  $ stanc rng.stan
  error: "@grad" cannot be used on "f_rng", because it draws random numbers, which have no gradient.
      ┌─ rng.stan:2:3
    1 │  functions {
    2 │    @grad
      │    ^^^^^ "@grad" cannot be used on "f_rng", because it draws random numbers, which have no gradient.
    3 │    real f_rng(real x) {
  [1]
  $ stanc void_return.stan
  error: "@grad" requires a function that returns real, but this function returns void.
      ┌─ void_return.stan:2:3
    1 │  functions {
    2 │    @grad
      │    ^^^^^ "@grad" requires a function that returns real, but this function returns void.
    3 │    void f(real x) {
  [1]
  $ stanc int_return.stan
  error: "@grad" requires a function that returns real, but this function returns int.
      ┌─ int_return.stan:2:3
    1 │  functions {
    2 │    @grad
      │    ^^^^^ "@grad" requires a function that returns real, but this function returns int.
    3 │    int f(real x) {
  [1]
  $ stanc vector_return.stan
  error: "@grad" requires a function that returns real, but this function returns vector.
      ┌─ vector_return.stan:2:3
    1 │  functions {
    2 │    @grad
      │    ^^^^^ "@grad" requires a function that returns real, but this function returns vector.
    3 │    vector f(vector x) {
  [1]
  $ stanc data_only.stan
  error: "@grad" requires a function with at least one differentiable (non-data, non-integer) argument.
      ┌─ data_only.stan:2:3
    1 │  functions {
    2 │    @grad
      │    ^^^^^ "@grad" requires a function with at least one differentiable (non-data, non-integer) argument.
    3 │    real f(data real x, int n) {
  [1]
  $ stanc complex_arg.stan
  error: "@grad" supports arguments of type real, vector, row_vector, matrix or arrays of them, and int types, but argument "z" has type complex.
      ┌─ complex_arg.stan:2:3
    1 │  functions {
    2 │    @grad
      │    ^^^^^ "@grad" supports arguments of type real, vector, row_vector, matrix or arrays of them, and int types, but argument 
      │          "z" has type complex.
    3 │    real f(complex z) {
  [1]
  $ stanc missing_with_grad.stan
  error: "@grad" function "f" must contain at least one "return with_grad(...)" statement.
      ┌─ missing_with_grad.stan:2:3
    1 │    functions {
    2 │ ╭    @grad
    3 │ │    real f(real x) {
    4 │ │      return x * x;
    5 │ │    }
      │ ╰────^ "@grad" function "f" must contain at least one "return with_grad(...)" statement.
    6 │    }
      = Return the value and partial derivatives for each non-data, non-integer parameter in order using "return with_grad(v, d1, ..., dk);".
  [1]
  $ stanc with_grad_in_expr.stan
  error: Inside a "@grad" function, "with_grad(...)" can only appear directly as the expression of a "return" statement: "return with_grad(v, d1, ..., dk);".
      ┌─ with_grad_in_expr.stan:4:14
    3 │    real f(real x) {
    4 │      real z = with_grad(x, 1);
      │               ^^^^^^^^^ Inside a "@grad" function, "with_grad(...)" can only appear directly as the expression of a 
      │                         "return" statement: "return with_grad(v, d1, ..., dk);".
    5 │      return with_grad(z, 1);
  [1]
  $ stanc with_grad_paren.stan
  error: Inside a "@grad" function, "with_grad(...)" can only appear directly as the expression of a "return" statement: "return with_grad(v, d1, ..., dk);".
      ┌─ with_grad_paren.stan:4:13
    3 │    real f(real x) {
    4 │      return (with_grad(x, 1));
      │              ^^^^^^^^^ Inside a "@grad" function, "with_grad(...)" can only appear directly as the expression of a 
      │                        "return" statement: "return with_grad(v, d1, ..., dk);".
    5 │    }
  [1]
  $ stanc with_grad_nested.stan
  error: Inside a "@grad" function, "with_grad(...)" can only appear directly as the expression of a "return" statement: "return with_grad(v, d1, ..., dk);".
      ┌─ with_grad_nested.stan:4:22
    3 │    real f(real x) {
    4 │      return with_grad(with_grad(x, 1), 1);
      │                       ^^^^^^^^^ Inside a "@grad" function, "with_grad(...)" can only appear directly as the expression of a 
      │                                 "return" statement: "return with_grad(v, d1, ..., dk);".
    5 │    }
  [1]
  $ stanc with_grad_nr.stan
  error: Inside a "@grad" function, "with_grad(...)" can only appear directly as the expression of a "return" statement: "return with_grad(v, d1, ..., dk);".
      ┌─ with_grad_nr.stan:4:5
    3 │    real f(real x) {
    4 │      with_grad(x, 1);
      │      ^^^^^^^^^ Inside a "@grad" function, "with_grad(...)" can only appear directly as the expression of a 
      │                "return" statement: "return with_grad(v, d1, ..., dk);".
    5 │      return with_grad(x, 1);
  [1]
  $ stanc wrong_arity.stan
  error: "with_grad" expects 3 arguments (value plus 2 partials), but 2 were supplied.
      ┌─ wrong_arity.stan:4:12
    3 │    real f(real x, real y) {
    4 │      return with_grad(x + y, 1);
      │             ^^^^^^^^^^^^^^^^^^^ "with_grad" expects 3 arguments (value plus 2 partials), but 2 were supplied.
    5 │    }
      = The first argument is the function value, followed by one partial derivative for each non-data, non-integer parameter in order (2 expected).
  [1]
  $ stanc data_arg_arity.stan
  error: "with_grad" expects 2 arguments (value plus 1 partial), but 3 were supplied.
      ┌─ data_arg_arity.stan:4:12
    3 │    real f(data real c, int n, real x) {
    4 │      return with_grad(c * x, 1, 2);
      │             ^^^^^^^^^^^^^^^^^^^^^^ "with_grad" expects 2 arguments (value plus 1 partial), but 3 were supplied.
    5 │    }
      = The first argument is the function value, followed by one partial derivative for each non-data, non-integer parameter in order (1 expected).
  [1]
  $ stanc wrong_value_type.stan
  error: The first argument (value) of "with_grad" must have type assignable to real, but found vector.
      ┌─ wrong_value_type.stan:4:22
    3 │    real f(vector x) {
    4 │      return with_grad(x, x);
      │                       ^ The first argument (value) of "with_grad" must have type assignable to real, but found vector.
    5 │    }
  [1]
  $ stanc wrong_partial_type.stan
  error: Partial derivative 1 of "with_grad" (for parameter "x") must have type assignable to vector, but found real.
      ┌─ wrong_partial_type.stan:4:30
    3 │    real f(data real c, vector x) {
    4 │      return with_grad(sum(x), 1.0);
      │                               ^^^ Partial derivative 1 of "with_grad" (for parameter 
      │                                   "x") must have type assignable to vector, but found real.
    5 │    }
  [1]
