generated quantities {
  real a;
  {
    vector[5] v = [1, 2, 3, 4, 5]';
    a = v[2:3][3];
  }
}
