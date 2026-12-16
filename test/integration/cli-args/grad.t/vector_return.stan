functions {
  tuple(real, real) f_vg(real x) { return (x, 1); }
  @grad(f_vg)
  vector f(real x);
}
parameters { real x; }
model { target += sum(f(x)); }
