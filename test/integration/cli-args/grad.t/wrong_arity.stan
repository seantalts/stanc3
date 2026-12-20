functions {
  @grad
  real f(real x, real y) {
    return with_grad(x + y, 1);
  }
}
