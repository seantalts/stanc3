functions {
  // one argument: the value and its derivative
  tuple(real, real) sq_vg(real x) {
    return (x * x, 2 * x);
  }
  @grad(sq_vg)
  real sq(real x);

  // a data argument and an int argument get no partial derivative; a
  // container argument gets a container of them
  tuple(real, vector) dot_vg(data vector a, int n, vector v) {
    return (dot_product(a, v), a);
  }
  @grad(dot_vg)
  real dot(data vector a, int n, vector v);

  // a density, with the function that it names defined after it
  @grad(my_normal_vg)
  real my_normal_lpdf(real y, real mu, real sigma);
  tuple(real, real, real, real) my_normal_vg(real y, real mu, real sigma) {
    real z = (y - mu) / sigma;
    return (-0.5 * z * z - log(sigma), -z / sigma, z / sigma,
            (z * z - 1) / sigma);
  }

  // the @grad function may reject: it computes the value
  tuple(real, real) checked_vg(real x) {
    if (x < 0) reject("x must be non-negative, found ", x);
    return (sqrt(x), 0.5 / sqrt(x));
  }
  @grad(checked_vg)
  real checked(real x);
}
data {
  vector[3] a;
}
parameters {
  real<lower=0> x;
  vector[3] v;
}
model {
  target += sq(x) + dot(a, 3, v) + checked(x);
  x ~ my_normal(0, 1);
}
