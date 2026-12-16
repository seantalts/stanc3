functions {
  tuple(real, real) f_vg(real x) {
    return (x ^ 2, 2 * x);
  }
  @grad(f_vg)
  real f(real x);
  real g(real x) {
    return x ^ 2;
  }
}
parameters {
  real x;
}
model {
  target += f(x) + g(x);
}
