functions {
  real f_vjp(real x, real y, real dy) {
    return 2 * x * dy;
  }
  @vjp(f_vjp)
  real f(real x) {
    return x ^ 2;
  }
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
