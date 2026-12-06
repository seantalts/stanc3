data {
  vector[2] dv;
  array[2] vector[2] dav;
  int c;
}
parameters {
  vector[2] v;
}
model {
  vector[2] x = dv;
  array[2] vector[2] y = dav;
  target += normal_lpdf(c ? x : v | 0, 1);
  target += normal_lpdf(c ? y[1] : v | 0, 1);
}
