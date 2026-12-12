functions {
  void check_positive(string fn, string arg, real x) {
    if (!(x > 0.0))
      reject(fn, ": ", arg, " is ", x, ", but must be positive!");
  }
}
data {
  real sigma;
}
transformed data {
  check_positive("data", "sigma", sigma);
}
parameters {
  real mu;
}
model {
  check_positive("model", "mu", mu);
}
