parameters {
  real mu;
}
model {
  tuple(real, vector[2]) t;
  t.1 = 1;
  t.2[1] = mu;
  t.2[2] = t.1;
  mu ~ normal(t.2[2] - t.2[1], 1);
}
generated quantities {
  tuple(real, real) g;
  g.1 = mu;
}
