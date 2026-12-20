functions {
  @grad @grad
  real f(real x) {
    return with_grad(x, 1);
  }
}
