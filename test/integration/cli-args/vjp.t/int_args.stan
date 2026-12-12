functions {
  real f_vjp(int n, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f(int n) { return n; }
}
