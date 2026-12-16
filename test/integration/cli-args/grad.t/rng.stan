functions {
  tuple(real, real) f_vg(real x) { return (x, 1); }
  @grad(f_vg)
  real f_rng(real x);
}
generated quantities { real y = f_rng(1); }
