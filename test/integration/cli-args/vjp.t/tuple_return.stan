functions {
  real sincos_vjp(real x, tuple(real, real) y, tuple(real, real) dy) {
    return dy.1 * y.2 - dy.2 * y.1;
  }
  @vjp(sincos_vjp)
  tuple(real, real) sincos(real x) { return (sin(x), cos(x)); }
}
parameters {
  real x;
}
model {
  tuple(real, real) sc = sincos(x);
  target += sc.1 + sc.2;
}
