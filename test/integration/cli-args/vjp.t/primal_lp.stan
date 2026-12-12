functions {
  real f_vjp(real x, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f_lp(real x) {
    target += x;
    return x;
  }
}
