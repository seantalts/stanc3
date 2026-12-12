functions {
  real odd(real x, int n) { return n == 0 ? 0 : x + even(x, n - 1); }
  real even(real x, int n) {
    if (n < 0) reject("n must not be negative");
    return n == 0 ? 1 : x * odd(x, n - 1);
  }
  real f_vjp(real x, real y, real dy) { return odd(x, 4) * dy; }
  @vjp(f_vjp)
  real f(real x) { return x; }
}
