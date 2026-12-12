functions {
  // a data argument gets no adjoint in the pullback's return type
  real f_vjp(real a, real b, real y, real dy) { return a * dy; }
  @vjp(f_vjp)
  real f(data real a, real b) { return a * b; }
}
data {
  real a;
}
parameters {
  real b;
}
model {
  target += f(a, b);
}
