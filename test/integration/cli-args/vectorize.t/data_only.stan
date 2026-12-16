functions {
  @vectorize
  real f(data real x, real a) { return a * x; }
}
parameters {
  vector[3] x;
}
model {
  target += sum(f(x, 1));
}
