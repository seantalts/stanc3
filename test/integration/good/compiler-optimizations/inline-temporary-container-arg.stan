functions {
  real f(vector v) {
    real s = 0;
    for (i in 1 : rows(v)) {
      s += v[i];
    }
    return s;
  }
}
data {
  vector[3] x;
}
parameters {
  real mu;
}
model {
  mu ~ normal(f([1, 2]'), 1);
  mu ~ normal(f([mu, 2]'), 1);
}
generated quantities {
  real a = f([1, 1.5, 2]');
  real b = f(head(softmax(x), 2));
}
