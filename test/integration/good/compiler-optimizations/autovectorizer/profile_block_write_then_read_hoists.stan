// A profile block writes `v[n]` and the next statement reads `v[n]` in a
<<<<<<<< HEAD:test/integration/good/compiler-optimizations/autovectorizer/profile_block_write_then_read_hoists.stan
// density. Both accesses select element n in iteration n, so the dependence
// stays within one iteration and both statements widen in source order.
// Desired outcome: fully vectorized.
//   `profile("mu") { v[1:N] = x[1:N] + 1; }` then
//   `target += normal_lpdf(y[1:N] | v[1:N], sigma)`
========
// density. Every mention of `v` in the loop is the element `v[n]`, so only
// iteration `n` touches it. Both statements vectorize and keep their order,
// and the write stays inside its profile block.
// Dependences: true a->b {Eq}
// Desired outcome: fully vectorized.
>>>>>>>> 108338302 (Vectorize a loop whose statements share a row-private element):test/integration/good/compiler-optimizations/autovectorizer/profile_block_write_then_read_widens.stan
data {
  int<lower=0> N;
  vector[N] x;
  vector[N] y;
}
parameters {
  real<lower=0> sigma;
}
model {
  vector[N] v;
  for (n in 1 : N) {
    profile("mu") {
      v[n] = x[n] + 1;
    }
    target += normal_lpdf(y[n] | v[n], sigma);
  }
}
