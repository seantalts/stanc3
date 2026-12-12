functions {
  // a data argument still gets an adjoint in the pullback's return type
  tuple(real, real) f_vjp(real a, real b, real y, real dy) {
    return (b * dy, a * dy);
  }
  @vjp(f_vjp)
  real f(data real a, real b) { return a * b; }
}
data {
  real a;
}
parameters {
  real b;
}
model {
  target += f(a, b);
}
