functions {
  @grad
  real f(data real c, vector x) {
    return with_grad(sum(x), 1.0);
  }
}
