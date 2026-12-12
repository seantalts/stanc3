functions {
  real f_rng(real x, real y, real dy) { return dy; }
  @vjp(f_rng)
  real f(real x) { return x; }
}
