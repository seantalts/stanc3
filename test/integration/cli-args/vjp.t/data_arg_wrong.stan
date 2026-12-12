functions {
  // the pullback must not return an adjoint for the data argument a
  tuple(real, real) f_vjp(real a, real b, real y, real dy) {
    return (b * dy, a * dy);
  }
  @vjp(f_vjp)
  real f(data real a, real b) { return a * b; }
}
