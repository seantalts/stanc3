functions {
  tuple(real, real) f_vg(real x, real y) { return (x, 1); }
  @grad(f_vg)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
