functions {
  @vectorize
  real f_rng(real x) { return normal_rng(x, 1); }
}
