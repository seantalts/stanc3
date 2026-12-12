functions {
  real f_vjp(real x, int y, int dy) { return dy; }
  @vjp(f_vjp)
  int f(real x) { return 1; }
}
