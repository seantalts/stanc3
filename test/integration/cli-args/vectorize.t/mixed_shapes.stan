functions {
  @vectorize
  real f(real x, real y) { return x + y; }
}
data {
  vector[3] v;
  array[3] real a;
}
generated quantities {
  vector[3] r = f(v, a);
}
