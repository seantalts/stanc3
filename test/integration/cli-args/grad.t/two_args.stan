functions {
  tuple(real, real) f_val(real x) { return (x, 1); }
  @grad(f_val, f_val)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
