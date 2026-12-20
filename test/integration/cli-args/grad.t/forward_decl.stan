functions {
  real fwd(real x);
  @grad
  real fwd(real x) {
    return with_grad(x * 3, 3);
  }
}
parameters {
  real x;
}
model {
  target += fwd(x);
}
