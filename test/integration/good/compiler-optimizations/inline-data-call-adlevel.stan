functions {
  vector fv(vector a) {
    return 2 * a;
  }
  tuple(real, real) ft(real a) {
    return (a, 2 * a);
  }
  real fr(real a, real b) {
    return a * b;
  }
}
data {
  vector[2] dv;
  real d;
}
parameters {
  real mu;
}
model {
  target += -0.5 * square(fr(mu, fv(dv)[1]));
  target += -0.5 * square(fr(mu, ft(d).1));
  target += -0.5 * square(fr(mu, sum(fv(dv))));
}
