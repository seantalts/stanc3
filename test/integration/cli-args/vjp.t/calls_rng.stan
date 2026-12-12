functions {
  real f_vjp(real x, real y, real dy) { return normal_rng(x, 1) * dy; }
  @vjp(f_vjp)
  real f(real x) { return x; }
}
