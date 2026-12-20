functions {
  @grad
  int f(real x) {
    return with_grad(1, 0);
  }
}
