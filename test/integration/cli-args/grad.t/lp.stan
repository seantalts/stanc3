functions {
  tuple(real, real) f_vg(real x) { return (x, 1); }
  @grad(f_vg)
  real f_lp(real x);
}
parameters { real x; }
model { target += f_lp(x); }
