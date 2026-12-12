functions {
  real f_vjp(real x, real dy) { return dy; }
  @vjp(f_vjp)
  real f(real x) { return x; }
}
