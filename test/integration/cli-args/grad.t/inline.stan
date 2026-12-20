functions {
  @grad
  real f(real x) {
    return with_grad(x * x, 2 * x);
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
