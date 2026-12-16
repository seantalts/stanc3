functions {
  @vectorize
  real my_normal_lpdf(real y, real mu, real sigma) {
    if (sigma <= 0) reject("sigma must be positive: ", sigma);
    return -0.5 * square((y - mu) / sigma) - log(sigma) - 0.5 * log(2 * pi());
  }
  @vectorize
  real my_pois_lpmf(int n, real lambda) {
    return n * log(lambda) - lambda - lgamma(n + 1);
  }
  @vectorize
  real sq(real x, real a) { return a * x * x; }
}
data {
  int N;
  vector[N] y;
  array[N] int k;
  array[N] real yr;
  matrix[2, 3] M;
  array[2] vector[3] av;
}
parameters { real mu; real<lower=0> sigma; vector[N] z; }
model {
  y ~ my_normal(mu, sigma);
  target += my_normal_lpdf(yr | z, sigma);
  target += my_normal_lupdf(y | mu, 2);
  k ~ my_pois(exp(mu));
  k ~ my_pois(exp(z));
  mu ~ my_normal(0, 1);
}
generated quantities {
  vector[N] s = sq(y, mu);
  matrix[2, 3] sm = sq(M, 2);
  array[2] vector[3] sa = sq(av, av);
  array[N] real sk = sq(k, 1.5);
  real t = sq(1, 2);
}
