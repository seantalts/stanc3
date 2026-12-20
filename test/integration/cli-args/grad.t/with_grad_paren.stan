functions {
  @grad
  real f(real x) {
    return (with_grad(x, 1));
  }
}
