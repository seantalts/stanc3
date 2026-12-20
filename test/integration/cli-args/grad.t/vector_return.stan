functions {
  @grad
  vector f(vector x) {
    return with_grad(x, x);
  }
}
