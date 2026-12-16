functions {
  real vjp(real x, tuple(real, real) y, tuple(real, real) dy) { return dy.1; }
  @vjp(vjp)
  tuple(real, real) f_vg(real x) { return (x, 1); }
  @grad(f_vg)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
