functions {
  tuple(real, real, real) f_vg(real x) { return (x, 1, 2); }
  @grad(f_vg)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
