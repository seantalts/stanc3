functions {
  // only b and c get adjoints, so the pullback returns tuple(real, vector)
  tuple(real, vector) g_vjp(real a, real b, vector c, real y, real dy) {
    return (a * sum(c) * dy, rep_vector(a * b * dy, rows(c)));
  }
  @vjp(g_vjp)
  real g(data real a, real b, vector c) { return a * b * sum(c); }
}
data {
  real a;
}
parameters {
  real b;
  vector[3] c;
}
model {
  target += g(a, b, c);
}
