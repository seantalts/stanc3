data {
  int N;
}
parameters {
  real mu;
}
model {
  vector[N] v;
  v = rep_vector(mu, N);
  mu ~ normal(sum(v), 1);
}
generated quantities {
  real out;
  {
    matrix[2, 3] z;
    z = [[1, 2, 3, 4], [4, 5, 6, 8]];
    row_vector[3] r = [1, 2, 3, 4];
    array[3] real a;
    a = {1.0, 2.0};
    out = sum(z) + sum(r) + sum(a);
  }
}
