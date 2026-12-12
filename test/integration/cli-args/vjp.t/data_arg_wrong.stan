functions {
  real f_vjp(real a, real b, real y, real dy) { return a * dy; }
  @vjp(f_vjp)
  real f(data real a, real b) { return a * b; }
}
