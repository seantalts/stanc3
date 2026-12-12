functions {
  real f_vjp(real x, real y, real dy) {
    if (x < 0) reject("negative");
    return dy;
  }
  @vjp(f_vjp)
  real f(real x) { return x; }
}
