@vectorize lets a call pass containers where a user function takes scalars:
the function runs on each element. A density (_lpdf, _lpmf, _lcdf, _lccdf)
sums the elements' values; any other function returns them in the
containers' shape. Only stanli runs such calls.

The calls keep the function's name and the arguments' container types
  $ stanc --debug-mir-pretty good.stan 2> /dev/null | grep -E "my_normal_l|my_pois_l|sq\(" | grep -v "^  real"
      target += my_normal_lupdf(y, mu, sigma);
      target += my_normal_lpdf(yr, z, sigma);
      target += my_normal_lupdf(y, mu, promote(2, real, data));
      target += my_pois_lupmf(k, exp(mu));
      target += my_pois_lupmf(k, exp(z));
      target += my_normal_lupdf(mu, promote(0, real, data),
    s = sq(y, mu);
    sm = sq(M, promote(2, real, data));
    sa = sq(av, av);
    sk = sq(k, 1.5);
    t = sq(promote(1, real, data), promote(2, real, data)); }
  $ stanc --debug-mir good.stan 2> /dev/null | grep -o "(name vectorize) (args ())" | uniq -c
     3 (name vectorize) (args ())

The C++ backend refuses a call with containers
  $ stanc good.stan
  error: A call passes containers to "my_normal_lpdf", which has a "@vectorize" annotation. Only stanli runs such calls; the C++ backend cannot compile them.
      ┌─ good.stan:2:3
    1 │  functions {
    2 │    @vectorize
      │    ^^^^^^^^^^ A call passes containers to "my_normal_lpdf", which has a "@vectorize" annotation. Only stanli runs such calls; the C++ backend cannot compile them.
    3 │    real my_normal_lpdf(real y, real mu, real sigma) {
  [1]

A program whose calls pass only scalars still compiles to C++
  $ stanc --debug-mir no_containers.stan | grep -o "(name vectorize) (args ())"
  (name vectorize) (args ())
  $ stanc no_containers.stan

The canonical form keeps the annotation
  $ stanc --print-canonical inline.stan | sed -n '/@vectorize/,/}/p'
    @vectorize real f(real x) {
      return x ^ 2;
    }

It composes with @grad and @vjp
  $ stanc --debug-mir-pretty compose.stan 2> /dev/null | grep -E "target \+=" 
      target += (sum(g(x)) + sum(h(x)));
      target += k_lupdf(y, mu);
      target += k_lupdf(y, x);

The optimizer does not inline a @vectorize function
  $ stanc --O1 --debug-optimized-mir-pretty inline.stan 2> /dev/null | sed -n '/^log_prob/,/^ *} }/p'
  log_prob {
    vector[3]
      x = (FnReadParam(constrain Identity)(dims(3))(mem_pattern AoS))__(
      );
    {
      target += (sum(f(x)) + f(x[1]));
    } }

Errors in the annotation
  $ stanc arity.stan
  error: "@vectorize" takes no arguments, but 1 were supplied.
      ┌─ arity.stan:2:3
    1 │  functions {
    2 │    @vectorize(f)
      │    ^^^^^^^^^^^^^ "@vectorize" takes no arguments, but 1 were supplied.
    3 │    real f(real x) { return x; }
  [1]
  $ stanc duplicate.stan
  error: A function can have at most one "@vectorize" annotation.
      ┌─ duplicate.stan:2:14
    1 │  functions {
    2 │    @vectorize @vectorize
      │    ---------- ^^^^^^^^^^ A function can have at most one "@vectorize" annotation.
      │    │
      │    First @vectorize annotation here.
    3 │    real f(real x) { return x; }
  [1]
  $ stanc lp.stan
  error: "@vectorize" cannot be used on "f_lp", because it can change the target with "target +=".
      ┌─ lp.stan:2:3
    1 │  functions {
    2 │    @vectorize
      │    ^^^^^^^^^^ "@vectorize" cannot be used on "f_lp", because it can change the target with "target +=".
    3 │    real f_lp(real x) { return x; }
  [1]
  $ stanc rng.stan
  error: "@vectorize" cannot be used on "f_rng", because it draws random numbers.
      ┌─ rng.stan:2:3
    1 │  functions {
    2 │    @vectorize
      │    ^^^^^^^^^^ "@vectorize" cannot be used on "f_rng", because it draws random numbers.
    3 │    real f_rng(real x) { return normal_rng(x, 1); }
  [1]
  $ stanc cdf.stan
  error: "@vectorize" cannot be used on "f_cdf", because a _cdf is a product over elements; vectorize its _lcdf instead.
      ┌─ cdf.stan:2:3
    1 │  functions {
    2 │    @vectorize
      │    ^^^^^^^^^^ "@vectorize" cannot be used on "f_cdf", because a _cdf is a product over elements; vectorize its _lcdf instead.
    3 │    real f_cdf(real x) { return x; }
  [1]
  $ stanc int_return.stan
  error: "@vectorize" requires a function that returns real, but this function returns int.
      ┌─ int_return.stan:2:3
    1 │  functions {
    2 │    @vectorize
      │    ^^^^^^^^^^ "@vectorize" requires a function that returns real, but this function returns int.
    3 │    int f(int x) { return x; }
  [1]
  $ stanc vector_arg.stan
  error: "@vectorize" requires arguments of type int or real, but argument "x" has type vector.
      ┌─ vector_arg.stan:2:3
    1 │  functions {
    2 │    @vectorize
      │    ^^^^^^^^^^ "@vectorize" requires arguments of type int or real, but argument 
      │               "x" has type vector.
    3 │    real f(vector x) { return sum(x); }
      = A call can pass a container where the function takes a scalar: the function then runs on each element.
  [1]
  $ stanc no_args.stan
  error: "@vectorize" requires a function with at least one argument.
      ┌─ no_args.stan:2:3
    1 │  functions {
    2 │    @vectorize
      │    ^^^^^^^^^^ "@vectorize" requires a function with at least one argument.
    3 │    real f() { return 1; }
  [1]
  $ stanc overloaded.stan
  error: A function with a "@vectorize" annotation cannot be overloaded, but "f" has more than one signature.
      ┌─ overloaded.stan:2:3
    1 │  functions {
    2 │    @vectorize
      │    ^^^^^^^^^^ A function with a "@vectorize" annotation cannot be overloaded, but 
      │               "f" has more than one signature.
    3 │    real f(real x) { return x; }
  [1]

Errors in calls
  $ stanc mixed_shapes.stan
  error: Ill-typed arguments supplied to function "f".
      ┌─ mixed_shapes.stan:10:17
    2 │    @vectorize
    3 │    real f(real x, real y) { return x + y; }
      │         - Function defined here.
    4 │  }
      ⋯  
    9 │  generated quantities {
   10 │    vector[3] r = f(v, a);
      │                  ^^^^^^^ Function called here.
   11 │  }
      = Supplied arguments:
        (vector, array[] real)
      = Available signatures:
        (real, real) => real
          The first argument must be real but got vector
  [1]
  $ stanc density_matrix.stan
  error: Ill-typed arguments supplied to function "f".
      ┌─ density_matrix.stan:12:3
    2 │    @vectorize
    3 │    real f_lpdf(real y, real mu) { return -square(y - mu); }
      │         ------ Function defined here.
    4 │  }
      ⋯  
   11 │  model {
   12 │    y ~ f(mu);
      │    ^^^^^^^^^^ Function called here.
   13 │  }
      = Supplied arguments:
        (matrix, real)
      = Available signatures:
        (real, real) => real
          The first argument must be real but got matrix
  [1]
  $ stanc density_2d_array.stan
  error: Ill-typed arguments supplied to function "f".
      ┌─ density_2d_array.stan:12:3
    2 │    @vectorize
    3 │    real f_lpdf(real y, real mu) { return -square(y - mu); }
      │         ------ Function defined here.
    4 │  }
      ⋯  
   11 │  model {
   12 │    y ~ f(mu);
      │    ^^^^^^^^^^ Function called here.
   13 │  }
      = Supplied arguments:
        (array[,] real, real)
      = Available signatures:
        (real, real) => real
          The first argument must be real but got array[,] real
  [1]
  $ stanc int_from_real.stan
  error: Ill-typed arguments supplied to function "f".
      ┌─ int_from_real.stan:12:3
    2 │    @vectorize
    3 │    real f_lpmf(int n, real lambda) { return n * log(lambda) - lambda; }
      │         ------ Function defined here.
    4 │  }
      ⋯  
   11 │  model {
   12 │    y ~ f(lambda);
      │    ^^^^^^^^^^^^^^ Function called here.
   13 │  }
      = Supplied arguments:
        (vector, real)
      = Available signatures:
        (int, real) => real
          The first argument must be int but got vector
  [1]
  $ stanc data_only.stan
  error: Ill-typed arguments supplied to function "f".
      ┌─ data_only.stan:9:17
    2 │    @vectorize
    3 │    real f(data real x, real a) { return a * x; }
      │         - Function defined here.
    4 │  }
      ⋯  
    8 │  model {
    9 │    target += sum(f(x, 1));
      │                  ^^^^^^^ Function called here.
   10 │  }
      = Supplied arguments:
        (vector, int)
      = Available signatures:
        (data real, real) => real
          The first argument must be real but got vector
  [1]
  $ stanc no_annotation.stan
  error: Ill-typed arguments supplied to function "f".
      ┌─ no_annotation.stan:8:17
    1 │  functions {
    2 │    real f(real x) { return x; }
      │         - Function defined here.
    3 │  }
      ⋯  
    7 │  generated quantities {
    8 │    vector[3] r = f(v);
      │                  ^^^^ Function called here.
    9 │  }
      = Supplied arguments:
        (vector)
      = Available signatures:
        (real) => real
          The first argument must be real but got vector
  [1]
