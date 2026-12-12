functions {
  real f_vjp(tuple(real, real) t, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f(data tuple(real, real) t) { return t.1 * t.2; }
}
