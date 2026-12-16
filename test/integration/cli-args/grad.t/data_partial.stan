functions {
  tuple(real, real) f_vg(data real a, real x) { return (a * x, a); }
  @grad(f_vg)
  real f(data real a, real x);
}
parameters { real x; }
model { target += f(1.0, x); }
