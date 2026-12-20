functions {
  @grad(f_vg)
  real f(real x) {
    return with_grad(x, 1);
  }
}
