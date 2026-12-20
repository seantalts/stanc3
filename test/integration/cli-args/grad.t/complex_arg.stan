functions {
  @grad
  real f(complex z) {
    return with_grad(get_real(z), z);
  }
}
