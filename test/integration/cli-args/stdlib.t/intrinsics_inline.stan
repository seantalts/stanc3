functions {
  real plain(real y) { return 2 * y; }
  real positional(real y) { return y + stanli_idx(); }
}
parameters {
  real y;
}
model {
  target += plain(y) + positional(y);
}
