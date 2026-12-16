functions {
  @vectorize
  real f(real x) { return x ^ 2; }
}
parameters {
  vector[3] x;
}
model {
  target += sum(f(x)) + f(x[1]);
}
