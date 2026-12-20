functions {
  @grad
  real f(data real x, int n) {
    return with_grad(x);
  }
}
