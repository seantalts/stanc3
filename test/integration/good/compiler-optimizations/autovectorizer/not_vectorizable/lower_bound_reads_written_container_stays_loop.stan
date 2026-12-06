// The loop runs from `k[1]` and assigns `k[i] = three[i]`. The lower bound
// reads the container that the body writes. The loop range is fixed when the
// loop starts, but vector statements would read the new `k[1]`.
// Desired outcome: left as a loop.
transformed data {
  array[4] int three = {3, 3, 3, 3};
  vector[4] w = [1, 2, 3, 4]';
}
parameters {
  real mu;
}
model {
  mu ~ normal(0, 1);
}
generated quantities {
  array[4] int k = {1, 1, 1, 1};
  vector[4] z = rep_vector(0, 4);
  for (i in k[1] : 4) {
    k[i] = three[i];
    z[i] = w[i];
  }
}
