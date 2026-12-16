functions {
  real f(real x) { return x; }
}
data {
  vector[3] v;
}
generated quantities {
  vector[3] r = f(v);
}
