functions {
  tuple(real, real) f_vg(real x) { return (x, 1); }
  real f_vjp(real x, real y, real dy) { return dy; }
  @vjp(f_vjp) @grad(f_vg)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
