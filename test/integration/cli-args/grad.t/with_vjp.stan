functions {
  real f_vjp(real x, real y, real dy) { return dy; }
  @vjp(f_vjp) @grad
  real f(real x) {
    return with_grad(x, 1);
  }
}
