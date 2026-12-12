functions {
  real twice(real string) { return 2 * string; }
}
data {
  int<lower=0> N;
}
parameters {
  real string;
}
model {
  real strings = twice(string);
  string ~ normal(0, 1);
  target += strings;
}
