functions {
  real f_vjp(real x, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f_rng(real x) { return normal_rng(x, 1); }
}
