functions {
  @grad
  real f(data real c, int n, real x) {
    return with_grad(c * x, 1, 2);
  }
}
