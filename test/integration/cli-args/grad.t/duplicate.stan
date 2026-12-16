functions {
  tuple(real, real) f_vg(real x) { return (x, 1); }
  @grad(f_vg) @grad(f_vg)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
