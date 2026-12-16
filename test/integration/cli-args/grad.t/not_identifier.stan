functions {
  @grad(3)
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
