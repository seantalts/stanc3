functions {
  int f(int x) {
    return x;
  }
}
generated quantities {
  int n = 0;
  {
    int i = 0;
    while (f(i) < 5 && n < 100) {
      i += 1;
      n += 1;
    }
  }
}
