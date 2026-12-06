functions {
  real f(vector x) {
    real s = 0;
    for (i in 1 : 2) {
      s += x[i] ^ 2;
    }
    return s;
  }
}
parameters {
  real mu;
}
model {
  target += -0.5 * f(rep_vector(mu, 2));
}
