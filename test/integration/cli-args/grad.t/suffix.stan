functions {
  tuple(real, real) f_vg_lp(real x) { return (x, 1); }
  @grad(f_vg_lp)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
