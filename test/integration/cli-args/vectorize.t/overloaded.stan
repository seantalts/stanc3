functions {
  @vectorize
  real f(real x) { return x; }
  real f(real x, real y) { return x + y; }
}
