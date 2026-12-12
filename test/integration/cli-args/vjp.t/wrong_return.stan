functions {
  real f_vjp(real a, real b, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f(real a, real b) { return a + b; }
}
