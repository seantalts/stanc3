functions {
  @grad
  real f_lp(real x) {
    return with_grad(x, 1);
  }
}
