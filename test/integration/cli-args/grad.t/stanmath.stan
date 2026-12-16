functions {
  @grad(exp)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
