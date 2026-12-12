functions {
  real f_vjp(real a, int n, real y, real dy) { return dy; }
  @vjp(f_vjp)
  real f(data real a, int n) { return a * n; }
}
