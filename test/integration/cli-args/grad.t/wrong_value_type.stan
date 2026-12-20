functions {
  @grad
  real f(vector x) {
    return with_grad(x, x);
  }
}
