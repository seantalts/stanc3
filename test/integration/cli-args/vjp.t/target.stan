functions {
  real f_vjp(real x, real y, real dy) {
    target += x;
    return dy;
  }
  @vjp(f_vjp)
  real f(real x) { return x; }
}
