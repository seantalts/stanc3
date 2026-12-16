functions {
  tuple(real, real) g_vg(real x) {
    return (log1p_exp(x), inv_logit(x));
  }
  @vectorize @grad(g_vg)
  real g(real x);
  real h_vjp(real x, real y, real dy) { return dy * 2 * x; }
  @vectorize @vjp(h_vjp)
  real h(real x) { return x ^ 2; }
  @vectorize @grad(k_vg)
  real k_lpdf(real y, real mu);
  tuple(real, real, real) k_vg(real y, real mu) {
    return (-0.5 * square(y - mu), mu - y, y - mu);
  }
}
data {
  vector[3] y;
}
parameters {
  vector[3] x;
  real mu;
}
model {
  target += sum(g(x)) + sum(h(x));
  y ~ k(mu);
  y ~ k(x);
}
