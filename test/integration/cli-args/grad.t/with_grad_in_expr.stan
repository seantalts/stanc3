functions {
  @grad
  real f(real x) {
    real z = with_grad(x, 1);
    return with_grad(z, 1);
  }
}
