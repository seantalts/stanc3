functions {
  real helper(real x) {
    if (x < 0) fatal_error("negative");
    return x;
  }
  real f_vjp(real x, real y, real dy) { return helper(x) * dy; }
  @vjp(f_vjp)
  real f(real x) { return x; }
}
