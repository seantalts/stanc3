functions {
  @vectorize
  real f_lpdf(real y, real mu) { return -square(y - mu); }
}
data {
  array[2, 2] real y;
}
parameters {
  real mu;
}
model {
  y ~ f(mu);
}
