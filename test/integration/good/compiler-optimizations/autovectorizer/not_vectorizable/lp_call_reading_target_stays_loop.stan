// foo_lp reads target() and adds to it. Each call must see the densities of
// the earlier iterations, so the density cannot be hoisted out of the loop.
// Desired outcome: left as a loop.
functions {
  void foo_lp(real x) {
    target += 0.1 * target();
  }
  void foo_lp(vector x) {
  }
}
data {
  int<lower=0> N;
  vector[N] y;
}
parameters {
  real mu;
}
model {
  for (n in 1 : N) {
    foo_lp(y[n]);
    y[n] ~ normal(mu, 1);
  }
}
