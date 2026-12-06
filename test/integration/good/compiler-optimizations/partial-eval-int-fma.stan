functions {
  real half(int k) {
    return k / 2.0;
  }
  real half(real k) {
    return k;
  }
}
data {
  int d;
  int N;
}
generated quantities {
  int q = (d * N + 1) %/% 2;
  real h = half(d * N + 1);
}
