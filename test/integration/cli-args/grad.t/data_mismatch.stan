functions {
  tuple(real, real) f_vg(data real x) { return (x, 1); }
  @grad(f_vg)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
