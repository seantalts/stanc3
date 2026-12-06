data {
  int n;
}
generated quantities {
  real r = 0;
  {
    int k = 0;
    if (n < 0) {
      vector[5 %/% k] v = rep_vector(1, 5 %/% k);
      r = sum(v);
    }
  }
}
