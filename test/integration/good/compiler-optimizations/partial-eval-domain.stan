data {
  real x;
  int n;
}
generated quantities {
  real a = log(1 - x);
  real b = log(1 + x);
  real c = log(falling_factorial(x, n));
  real d = log(rising_factorial(x, n));
  int y = bernoulli_rng(inv_logit(x));
}
