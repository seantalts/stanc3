// The inner loop runs no iterations when i >= N - 1, and the loop over 3:1
// never runs. Their densities do not depend on the loop variable, so each would
// be scaled by upper - lower + 1, which is -1 for 3:1 and for i = N.
// Desired outcome: both densities are vectorized, each inside
// `if (upper >= lower)`. The outer loop stays.
data {
  int<lower=0> N;
}
parameters {
  vector[N] x;
  real mu;
}
model {
  for (i in 1 : N) {
    for (j in (i + 2) : N) {
      target += normal_lpdf(x[i] | 0, 2);
    }
  }
  for (i in 3 : 1) {
    target += normal_lpdf(mu | 1, 2);
  }
}
