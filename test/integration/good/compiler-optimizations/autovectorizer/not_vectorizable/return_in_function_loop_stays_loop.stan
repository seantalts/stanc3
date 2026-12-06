// A loop in a function body returns early when `y[i] < 0`. The density must
// not be added for the elements after that point.
// Desired outcome: left as a loop.
// A `return` anywhere in the loop body keeps the whole loop as written.
functions {
  real f_lp(vector y) {
    for (i in 1 : rows(y)) {
      if (y[i] < 0) {
        return 0;
      }
      target += normal_lpdf(y[i] | 0, 1);
    }
    return 1;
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
  real r = f_lp(y + mu);
}
