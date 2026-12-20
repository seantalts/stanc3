functions {
  // Outside @grad, with_grad is an ordinary identifier and function name
  real with_grad(real x, real y) {
    return x + y;
  }

  // one argument: the value and its derivative
  @grad
  real sq(real x) {
    return with_grad(x * x, 2 * x);
  }

  // a data argument and an int argument get no partial derivative; a
  // container argument gets a container of them
  @grad
  real dot(data vector a, int n, vector v) {
    return with_grad(dot_product(a, v), a);
  }

  // a density with an early support guard
  @grad
  real my_normal_lpdf(real y, real mu, real sigma) {
    if (sigma <= 0) return negative_infinity();
    real z = (y - mu) / sigma;
    return with_grad(-0.5 * z * z - log(sigma), -z / sigma, z / sigma,
                     (z * z - 1) / sigma);
  }

  // reject is allowed directly inside @grad
  @grad
  real checked(real x) {
    if (x < 0) reject("x must be non-negative, found ", x);
    return with_grad(sqrt(x), 0.5 / sqrt(x));
  }

  // int value and int partial promoted to real
  @grad
  real promoted(real x) {
    return with_grad(0, 1);
  }

  // overloaded @grad functions get distinct helper names
  @grad
  real ov(real x) {
    return with_grad(x * x, 2 * x);
  }
  @grad
  real ov(real x, real y) {
    return with_grad(x * y, y, x);
  }

  // early return with dynamically sized container parameters
  @grad
  real guarded_containers(real x, vector v, row_vector rv, matrix m,
                          array[] real a, array[] vector av) {
    if (x <= 0) return negative_infinity();
    return with_grad(log(x) + sum(v) + sum(rv) + sum(m) + sum(a),
                     1.0 / x,
                     rep_vector(1.0, rows(v)),
                     rep_row_vector(1.0, cols(rv)),
                     rep_matrix(1.0, rows(m), cols(m)),
                     rep_array(1.0, size(a)),
                     rep_array(rep_vector(0.0, size(av) > 0 ? rows(av[1]) : 0),
                               size(av)));
  }
}
data {
  vector[3] a;
}
parameters {
  real<lower=0> x;
  real y;
  vector[3] v;
  row_vector[2] rv;
  matrix[2, 2] m;
  array[2] real arr;
  array[2] vector[2] av;
}
model {
  real wg = with_grad(x, y);
  target += wg + sq(x) + dot(a, 3, v) + checked(x) + promoted(x)
            + ov(x) + ov(x, y)
            + guarded_containers(x, v, rv, m, arr, av);
  x ~ my_normal(0, 1);
}
