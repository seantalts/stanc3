functions {
  @grad
  real f(real x) {
    with_grad(x, 1);
    return with_grad(x, 1);
  }
}
