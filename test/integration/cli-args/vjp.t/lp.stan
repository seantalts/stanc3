functions {
  real f_lp(real x, real y, real dy) { return dy; }
  @vjp(f_lp)
  real f(real x) { return x; }
}
