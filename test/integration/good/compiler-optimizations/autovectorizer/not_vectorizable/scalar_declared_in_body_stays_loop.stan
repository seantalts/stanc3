// A scalar t is declared in the loop body and read by the assignment. Hoisting
// the assignment would read t outside its scope.
// Desired outcome: left as a loop.
data {
  int<lower=0> N;
  vector[N] y;
}
generated quantities {
  vector[N] z;
  for (i in 1 : N) {
    real t;
    z[i] = y[i] + t;
  }
}
