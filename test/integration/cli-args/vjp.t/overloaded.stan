functions {
  real f_vjp(real x, real y, real dy) { return 2 * x * dy; }
  vector f_vjp(vector x, vector y, vector dy) { return 2 * x .* dy; }
  @vjp(f_vjp)
  real f(real x) { return x ^ 2; }
  @vjp(f_vjp)
  vector f(vector x) { return x .* x; }
}
parameters {
  real a;
  vector[2] v;
}
model {
  target += f(a) + sum(f(v));
}
