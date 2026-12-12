functions {
  real f_vjp(real x, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f(real x);
  real f(real x) { return x; }
}
