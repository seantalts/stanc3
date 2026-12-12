functions {
  real f_vjp(real a, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f(data real a) { return a; }
}
