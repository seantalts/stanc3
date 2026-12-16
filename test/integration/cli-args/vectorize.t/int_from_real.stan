functions {
  @vectorize
  real f_lpmf(int n, real lambda) { return n * log(lambda) - lambda; }
}
data {
  vector[3] y;
}
parameters {
  real<lower=0> lambda;
}
model {
  y ~ f(lambda);
}
