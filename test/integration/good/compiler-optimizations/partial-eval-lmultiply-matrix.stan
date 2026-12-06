data {
  matrix[2, 2] A;
  matrix[2, 2] B;
  real x;
}
generated quantities {
  matrix[2, 2] P = A * log(B);
  matrix[2, 2] Q = x * log(B);
}
