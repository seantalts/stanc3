functions {
  @grad(a, b)
  real f(real x) {
    return with_grad(x, 1);
  }
}
