--stdlib: function definitions can replace Stan Math signatures

Without --stdlib, a definition with a Stan Math signature is an error
  $ stanc shadow.stanfunctions
  error: Function "normal_lpdf" is already declared in the Stan Math library with signature (real, real, real) => real
      ┌─ shadow.stanfunctions:1:1
    1 │ ╭  real normal_lpdf(real y, real mu, real sigma) {
    2 │ │    return -0.5 * square((y - mu) / sigma) - log(sigma);
    3 │ │  }
      │ ╰──^ Function "normal_lpdf" is already declared in the Stan Math library with signature (real, real, real) => real
    4 │    real std_normal_lcdf(real y) {
  [1]

With --stdlib, calls with these signatures go to the definitions, and the other
signatures still go to Stan Math
  $ stanc --stdlib --debug-mir shadow.stanfunctions | grep -o "(\(UserDefined\|StanLib\) [A-Za-z_0-9]*" | sort | uniq -c
     1 (StanLib Phi
     2 (StanLib log
     2 (StanLib log1p_exp
     1 (StanLib log_diff_exp
     1 (StanLib normal_lpdf
     1 (StanLib square
     1 (UserDefined log_inv_logit_diff
     2 (UserDefined normal_lpdf
     1 (UserDefined std_normal_lcdf

Two definitions with the same signature are still an error
  $ stanc --stdlib shadow_twice.stanfunctions
  error: Function "normal_lpdf" has already been declared for signature (real, real, real) => real
      ┌─ shadow_twice.stanfunctions:4:1
    1 │    real normal_lpdf(real y, real mu, real sigma) {
      │         ----------- Previous declaration here.
    2 │      return 0;
    3 │    }
    4 │ ╭  real normal_lpdf(real y, real mu, real sigma) {
    5 │ │    return 1;
    6 │ │  }
      │ ╰──^ Function "normal_lpdf" has already been declared for signature (real, real, real) => real
    7 │    
  [1]

--stdlib: the typed intrinsics

  $ stanc --stdlib --debug-mir-pretty intrinsics.stanfunctions
  functions {
    real intrinsics(real y, vector v, matrix m, array[] int n) {
      {
        real lp;
        lp = promote(0, real, var);
        if(any_empty()) return promote(0, real, var);
        if(include_summand()) lp = (lp + 1);
        if(include_summand(y, v, m, n)) lp = (lp + fixed6(y));
        if((stanli_idx() > 0)) lp = (lp + 1);
        data int d_1dim__ = rows(m);
        FnValidateSize__("d", "rows(m)", d_1dim__);
        vector[d_1dim__] d;
        d = ldlt_d(m);
        return ((lp + sum(d)) + fixed6(promote(1, real, data)));
      }
    } }
  
  generate_quantities {
    if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
    if(!(emit_generated_quantities__)) return; }
  

They are StanLib calls in the MIR
  $ stanc --stdlib --debug-mir intrinsics.stanfunctions | grep -o "(StanLib \(include_summand\|any_empty\|stanli_idx\|fixed6\|ldlt_d\) [A-Za-z]*" | sort | uniq -c
     1 (StanLib any_empty FnPlain
     2 (StanLib fixed6 FnPlain
     2 (StanLib include_summand FnPlain
     1 (StanLib ldlt_d FnPlain
     1 (StanLib stanli_idx FnPlain

Without --stdlib none of them exist
  $ for f in only_*.stanfunctions; do stanc $f 2>&1 | grep -o "undeclared identifier \"[a-z_0-9]*\""; done
  undeclared identifier "any_empty"
  undeclared identifier "fixed6"
  undeclared identifier "include_summand"
  undeclared identifier "ldlt_d"
  undeclared identifier "stanli_idx"

They pass through the optimizer
  $ stanc --stdlib --O1 --debug-optimized-mir intrinsics.stanfunctions | grep -o "(StanLib \(include_summand\|any_empty\|stanli_idx\|fixed6\|ldlt_d\) [A-Za-z]*" | sort | uniq -c
     1 (StanLib any_empty FnPlain
     2 (StanLib fixed6 FnPlain
     2 (StanLib include_summand FnPlain
     1 (StanLib ldlt_d FnPlain
     1 (StanLib stanli_idx FnPlain

include_summand takes at most 4 arguments, none of them functions
  $ stanc --stdlib include_summand_5.stanfunctions
  error: "include_summand" takes at most 4 arguments, but 5 were supplied.
      ┌─ include_summand_5.stanfunctions:2:10
    1 │  int f(real a) {
    2 │    return include_summand(a, a, a, a, a);
      │           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ "include_summand" takes at most 4 arguments, but 5 were supplied.
    3 │  }
  [1]
  $ stanc --stdlib include_summand_fn.stanfunctions
  error: "include_summand" cannot take an argument of type (real) => real.
      ┌─ include_summand_fn.stanfunctions:5:29
    4 │  int f(real a) {
    5 │    return include_summand(a, g);
      │                              ^ "include_summand" cannot take an argument of type 
      │                                (real) => real.
    6 │  }
  [1]

The other intrinsics have fixed signatures
  $ stanc --stdlib ldlt_d_vector.stanfunctions
  error: Ill-typed arguments supplied to function "ldlt_d".
      ┌─ ldlt_d_vector.stanfunctions:2:10
    1 │  vector f(vector v) {
    2 │    return ldlt_d(v);
      │           ^^^^^^^^^ Function called here.
    3 │  }
      = Supplied arguments:
        (vector)
      = Available signatures:
        (matrix) => vector
          The first argument must be matrix but got vector
  [1]

Regular programs can still use the intrinsic names, but the stdlib cannot
redefine them
  $ stanc own_fixed6.stanfunctions
  $ stanc --stdlib own_fixed6.stanfunctions
  error: Identifier "fixed6" is a --stdlib intrinsic and cannot be redefined.
      ┌─ own_fixed6.stanfunctions:1:6
    1 │  real fixed6(real x) {
      │       ^^^^^^ Identifier "fixed6" is a --stdlib intrinsic and cannot be redefined.
    2 │    return x;
  [1]

--stdlib: void check helpers with string parameters

Calls to the helpers are inlined, with the string literals merged and the
helpers removed. Non-trivial arguments are bound to temporaries.
  $ stanc --stdlib --debug-mir-pretty helpers.stanfunctions
  functions {
    real normal_lpdf(real y, real mu, real sigma) {
      {
        {
          if(!((sigma > 0.0))) {
            if((stanli_idx() > 0)) FnReject__("normal_lpdf: Scale parameter[",
                                              stanli_idx(), "] is ", sigma,
                                              ", but must be positive!");
            FnReject__("normal_lpdf: Scale parameter is ", sigma,
                       ", but must be positive!");
          }
        }
        return ((-(0.5) * square(((y - mu) / sigma))) - log(sigma));
      }
    }
    real wishart_cholesky_lpdf(matrix L_W, real nu, matrix L_S) {
      {
        {
          {
            if((rows(L_W) != cols(L_W))) FnFatalError__("wishart_cholesky_lpdf: Expecting a square matrix; rows of Cholesky random variable (",
                                                        rows(L_W),
                                                        ") and columns of Cholesky random variable (",
                                                        cols(L_W),
                                                        ") must match in size");
          }
          for(i_inline1__ in 1:rows(L_W)) {
            real d_inline1__;
            d_inline1__ = L_W[i_inline1__, i_inline1__];
            if(!((d_inline1__ > 0))) {
              FnPrint__("wishart_cholesky_lpdf: Cholesky random variable has diagonal ",
                        d_inline1__);
              FnReject__("wishart_cholesky_lpdf: Cholesky random variable[",
                         i_inline1__, "] is ", d_inline1__,
                         ", but must be positive!");
            }
          }
        }
        {
          matrix check_cholesky_L1__;
          check_cholesky_L1__ = (L_S * promote(2, real, data));
          {
            if((rows(check_cholesky_L1__) != cols(check_cholesky_L1__))) 
            FnFatalError__("wishart_cholesky_lpdf: Expecting a square matrix; rows of Cholesky scale matrix (",
                           rows(check_cholesky_L1__),
                           ") and columns of Cholesky scale matrix (",
                           cols(check_cholesky_L1__), ") must match in size");
          }
          for(i_inline2__ in 1:rows(check_cholesky_L1__)) {
            real d_inline2__;
            d_inline2__ = check_cholesky_L1__[i_inline2__, i_inline2__];
            if(!((d_inline2__ > 0))) {
              FnPrint__("wishart_cholesky_lpdf: Cholesky scale matrix has diagonal ",
                        d_inline2__);
              FnReject__("wishart_cholesky_lpdf: Cholesky scale matrix[",
                         i_inline2__, "] is ", d_inline2__,
                         ", but must be positive!");
            }
          }
        }
        {
          real check_positive_x1__;
          check_positive_x1__ = (nu - promote(rows(L_W), real, data));
          if(!((check_positive_x1__ > 0.0))) {
            if((stanli_idx() > 0)) FnReject__("wishart_cholesky_lpdf: Degrees of freedom[",
                                              stanli_idx(), "] is ",
                                              check_positive_x1__,
                                              ", but must be positive!");
            FnReject__("wishart_cholesky_lpdf: Degrees of freedom is ",
                       check_positive_x1__, ", but must be positive!");
          }
        }
        return promote(0, real, var);
      }
    } }
  
  generate_quantities {
    if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
    if(!(emit_generated_quantities__)) return; }
  

No string parameter or helper definition reaches the MIR
  $ stanc --stdlib --debug-mir helpers.stanfunctions | grep -c "PString\|UString\|(fdname check_\|(UserDefined check_"
  0
  [1]

Helpers can also be called outside the functions block
  $ stanc --stdlib --debug-mir-pretty helpers_model.stan | sed -n '/prepare_data/,/^generate_quantities/p'
  prepare_data {
    data real sigma;
    {
      if(!((sigma > 0.0))) FnReject__("data: sigma is ", sigma,
                                      ", but must be positive!");
    } }
  
  log_prob {
    real mu;
    {
      {
        if(!((mu > 0.0))) FnReject__("model: mu is ", mu,
                                     ", but must be positive!");
      }
    } }
  
  generate_quantities {

The program prints back with its string parameters
  $ stanc --stdlib --auto-format helpers.stanfunctions | head -12
  void check_positive(string fn, string arg, real x) {
    if (!(x > 0.0)) {
      if (stanli_idx() > 0) 
        reject(fn, ": ", arg, "[", stanli_idx(), "] is ", x,
               ", but must be positive!");
      reject(fn, ": ", arg, " is ", x, ", but must be positive!");
    }
  }
  void check_square(string fn, string arg, matrix m) {
    if (rows(m) != cols(m)) 
      fatal_error(fn, ": Expecting a square matrix; rows of ", arg, " (",
                  rows(m), ") and columns of ", arg, " (", cols(m),

Without --stdlib, string parameters and string arguments are errors
  $ stanc helpers.stanfunctions
  error: Function parameters of type "string" are only allowed with --stdlib.
      ┌─ helpers.stanfunctions:1:28
    1 │  void check_positive(string fn, string arg, real x) {
      │                             ^^ Function parameters of type "string" are only allowed with --stdlib.
    2 │    if (!(x > 0.0)) {
      = String parameters are only available when compiling the Stan standard library with --stdlib.
  [1]
  $ stanc string_to_non_helper.stanfunctions
  error: String literals can only be passed to functions with --stdlib.
      ┌─ string_to_non_helper.stanfunctions:5:3
    4 │  void h(real x) {
    5 │    g("a");
      │    ^^^^^^^ String literals can only be passed to functions with --stdlib.
    6 │  }
      = String parameters are only available when compiling the Stan standard library with --stdlib.
  [1]

A variable can have the name of a helper
  $ stanc --stdlib --debug-mir-pretty helper_var_same_name.stanfunctions | sed -n '/real g/,/^    }/p'
    real g(real x) {
      {
        real check;
        check = x;
        {
          if((check < 0)) FnReject__("g is negative");
        }
        return check;
      }

Errors in helper definitions
  $ stanc --stdlib helper_nonvoid.stanfunctions
  error: Function "f" has "string" parameters, so it must return void.
      ┌─ helper_nonvoid.stanfunctions:1:1
    1 │ ╭  real f(string fn, real x) {
    2 │ │    return x;
    3 │ │  }
      │ ╰──^ Function "f" has "string" parameters, so it must return void.
    4 │    
  [1]
  $ stanc --stdlib helper_decl.stanfunctions
  error: Function "f" has "string" parameters, so it must be defined with a body where it is declared.
      ┌─ helper_decl.stanfunctions:1:1
    1 │  void f(string fn, real x);
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^ Function "f" has "string" parameters, so it must be defined with a body where it is declared.
  [1]
  $ stanc --stdlib helper_suffix.stanfunctions
  error: Function "f_lp" has "string" parameters, so its name cannot end in a suffix such as _lp, _rng, _lpdf or _jacobian.
      ┌─ helper_suffix.stanfunctions:1:6
    1 │  void f_lp(string fn, real x) {
      │       ^^^^ Function "f_lp" has "string" parameters, so its name cannot end in a suffix such as _lp, _rng, _lpdf or _jacobian.
    2 │    print(fn);
  [1]
  $ stanc --stdlib helper_recursive.stanfunctions
  error: Functions with "string" parameters are inlined, so they cannot be recursive. Found the cycle f -> f.
      ┌─ helper_recursive.stanfunctions:1:6
    1 │  void f(string fn, real x) {
      │       ^ Functions with "string" parameters are inlined, so they cannot be recursive. Found the cycle f -> f.
    2 │    if (x > 0) f(fn, x - 1);
  [1]
  $ stanc --stdlib helper_mutual.stanfunctions
  error: Functions with "string" parameters are inlined, so they cannot be recursive. Found the cycle f -> h -> f.
      ┌─ helper_mutual.stanfunctions:4:6
    3 │  }
    4 │  void f(string fn, real x) {
      │       ^ Functions with "string" parameters are inlined, so they cannot be recursive. Found the cycle f -> h -> f.
    5 │    g(fn, x);
  [1]
  $ stanc --stdlib helper_return.stanfunctions
  error: A function with "string" parameters is inlined at each call, so it cannot contain "return;".
      ┌─ helper_return.stanfunctions:2:14
    1 │  void f(string fn, real x) {
    2 │    if (x > 0) return;
      │               ^^^^^^^ A function with "string" parameters is inlined at each call, so it cannot contain 
      │                       "return;".
    3 │    reject(fn);
  [1]
  $ stanc --stdlib helper_misuse.stanfunctions
  error: The "string" parameter "fn" can only be passed to print, reject, fatal_error, or a "string" parameter of another function.
      ┌─ helper_misuse.stanfunctions:2:12
    1 │  void f(string fn, real x) {
    2 │    real y = fn;
      │             ^^ The "string" parameter "fn" can only be passed to print, reject, fatal_error, or a 
      │                "string" parameter of another function.
    3 │  }
  [1]
  $ stanc --stdlib helper_shadow.stanfunctions
  error: Identifier "fn" is already in use.
      ┌─ helper_shadow.stanfunctions:2:8
    1 │  void f(string fn, real x) {
      │                -- Previous declaration here.
    2 │    real fn = x;
      │         ^^ Identifier "fn" is already in use.
    3 │  }
  [1]
  $ stanc --stdlib helper_overload.stanfunctions
  error: Function "f" has "string" parameters, so it cannot be overloaded or share a name with another function.
      ┌─ helper_overload.stanfunctions:4:6
    1 │  void f(string fn, real x) {
      │       - Previous declaration here.
    2 │    reject(fn);
    3 │  }
    4 │  void f(string fn, vector x) {
      │       ^ Function "f" has "string" parameters, so it cannot be overloaded or share a name with another function.
    5 │    reject(fn);
  [1]

Errors in calls to helpers
  $ stanc --stdlib helper_no_strings.stanfunctions
  error: Function "f" has "string" parameters, so each call must pass a string literal or "string" parameter for them.
      ┌─ helper_no_strings.stanfunctions:5:3
    4 │  void g(real x) {
    5 │    f(x);
      │    ^^^^^ Function "f" has "string" parameters, so each call must pass a string literal or 
      │          "string" parameter for them.
    6 │  }
  [1]
  $ stanc --stdlib helper_expr_for_string.stanfunctions
  error: Function "f" has "string" parameters, so each call must pass a string literal or "string" parameter for them.
      ┌─ helper_expr_for_string.stanfunctions:5:3
    4 │  void g(real x) {
    5 │    f(x, x);
      │    ^^^^^^^^ Function "f" has "string" parameters, so each call must pass a string literal or 
      │             "string" parameter for them.
    6 │  }
  [1]
  $ stanc --stdlib helper_expr_for_string2.stanfunctions
  error: Argument 1 of "f" is a "string" parameter, so it must be a string literal or a "string" parameter.
      ┌─ helper_expr_for_string2.stanfunctions:5:5
    4 │  void g(real x) {
    5 │    f(x, "a");
      │      ^ Argument 1 of "f" is a "string" parameter, so it must be a string literal or a 
      │        "string" parameter.
    6 │  }
  [1]
  $ stanc --stdlib helper_string_for_value.stanfunctions
  error: Argument 2 of "f" is not a "string" parameter.
      ┌─ helper_string_for_value.stanfunctions:5:10
    4 │  void g(real x) {
    5 │    f("a", "b");
      │           ^^^ Argument 2 of "f" is not a "string" parameter.
    6 │  }
  [1]
  $ stanc --stdlib helper_arity.stanfunctions
  error: Function "f" takes 2 arguments but 3 were supplied.
      ┌─ helper_arity.stanfunctions:5:3
    4 │  void g(real x) {
    5 │    f("a", x, x);
      │    ^^^^^^^^^^^^^ Function "f" takes 2 arguments but 3 were supplied.
    6 │  }
  [1]
  $ stanc --stdlib helper_type.stanfunctions
  error: Ill-typed arguments supplied to function "f".
      ┌─ helper_type.stanfunctions:5:3
    1 │  void f(string fn, real x) {
      │       - Function defined here.
    2 │    reject(fn);
    3 │  }
    4 │  void g(vector x) {
    5 │    f("a", x);
      │    ^^^^^^^^^^ Function called here.
    6 │  }
      = Supplied arguments:
        (vector)
      = Available signatures:
        (real) => void
          The first argument must be real but got vector
  [1]
  $ stanc --stdlib string_to_non_helper.stanfunctions
  error: String arguments can only be passed to a void function with "string" parameters, but "g" has none.
      ┌─ string_to_non_helper.stanfunctions:5:3
    4 │  void h(real x) {
    5 │    g("a");
      │    ^^^^^^^ String arguments can only be passed to a void function with "string" parameters, but 
      │            "g" has none.
    6 │  }
  [1]

String literals are not expressions, and string is the only identifier that
can be a parameter type
  $ stanc --stdlib string_in_expression.stanfunctions
  error: Syntax error: Ill-formed expression.
      ┌─ string_in_expression.stanfunctions:5:12
    4 │  real h(real x) {
    5 │    return g("a");
      │             ^^^ here.
    6 │  }
      = String literals can only be passed to a function call statement.
  [1]
  $ stanc --stdlib not_string.stanfunctions
  error: Syntax error: Ill-formed function argument.
      ┌─ not_string.stanfunctions:1:8
    1 │  void f(strin fn, real x) {
      │         ^^^^^ here.
    2 │    print(x);
      = Expected a type but found identifier "strin".
  [1]

The optimizer does not merge or move stanli_idx(), any_empty() or
include_summand(...), even when it unrolls the loop
  $ stanc --stdlib --Oexperimental --debug-optimized-mir-pretty intrinsics_optimized.stanfunctions | grep -o "lcm[0-9]*__ = [a-z_]*(\|stanli_idx()\|any_empty()\|include_summand(y)" | sort | uniq -c
     5 any_empty()
     3 include_summand(y)
     6 stanli_idx()

and it does not inline a function that calls one of them
  $ stanc --stdlib --O1 --debug-optimized-mir-pretty intrinsics_inline.stan | sed -n '/^log_prob/,/^ *} }/p'
  log_prob {
    real y = (FnReadParam(constrain Identity)(dims())(mem_pattern AoS))__();
    {
      real inline_plain_return3__;
      {
        inline_plain_return3__ = (promote(2, real, data) * y);
      }
      target += (inline_plain_return3__ + positional(y));
    } }

string is not a keyword, so a normal model can use it as a name
  $ stanc string_name.stan
  $ stanc --stdlib string_name.stan
