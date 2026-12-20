functions {
  @grad
  real f_rng(real x) {
    return with_grad(x, 1);
  }
}
