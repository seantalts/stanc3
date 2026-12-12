functions {
  tuple(real, real, real) g_vjp(real x, real y, real dy, real e, real de) {
    return (de, de, de);
  }
  @vjp(g_vjp)
  real f_vjp(real x, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f(real x) { return x; }
}
