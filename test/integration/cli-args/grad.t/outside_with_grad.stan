functions {
  real with_grad(real x) {
    return x + 1;
  }
}
parameters {
  real x;
}
model {
  real with_grad = 2.0;
  target += with_grad + x;
}
