functions {
  @grad()
  real f(real x);
}
parameters { real x; }
model { target += f(x); }
