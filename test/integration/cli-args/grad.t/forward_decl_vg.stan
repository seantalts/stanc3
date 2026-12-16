functions {
  tuple(real, real) f_vg(real x);
  @grad(f_vg)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
