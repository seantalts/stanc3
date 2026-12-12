functions {
  // _lpdf and _lpmf functions only return a value, so they can have @vjp
  tuple(real, real) g_vjp(real y, real mu, real lp, real dlp) {
    return (dlp * (mu - y), dlp * (y - mu));
  }
  @vjp(g_vjp)
  real g_lpdf(real y, real mu) { return -0.5 * square(y - mu); }
  real h_vjp(int n, real mu, real lp, real dlp) { return n * dlp; }
  @vjp(h_vjp)
  real h_lpmf(int n, real mu) { return n * mu; }
}
parameters {
  real mu;
}
model {
  target += g_lpdf(1 | mu) + h_lpmf(2 | mu);
  1 ~ g(mu);
}
