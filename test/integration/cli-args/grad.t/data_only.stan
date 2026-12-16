functions {
  tuple(real, real) f_vg(data real x) { return (x, 1); }
  @grad(f_vg)
  real f(data real x);
}
model { target += f(1.0); }
