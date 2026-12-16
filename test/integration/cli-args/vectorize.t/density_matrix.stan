functions {
  @vectorize
  real f_lpdf(real y, real mu) { return -square(y - mu); }
}
data {
  matrix[2, 2] y;
}
parameters {
  real mu;
}
model {
  y ~ f(mu);
}
