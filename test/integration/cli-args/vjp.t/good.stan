functions {
  // a scalar function of one argument
  real std_normal_lcdf_core_vjp(real x, real y, real dy) {
    return dy * exp(std_normal_lpdf(x) - y);
  }
  @vjp(std_normal_lcdf_core_vjp)
  real std_normal_lcdf_core(real x) {
    return log(Phi(x));
  }

  // two arguments: the pullback returns a tuple of adjoints
  tuple(real, real) log_inv_logit_diff_vjp(real a, real b, real y, real dy) {
    real inv_expm1_ab = 1.0 / expm1(a - b);
    return (dy * (inv_logit(-a) + inv_expm1_ab),
            dy * (-inv_logit(b) - inv_expm1_ab));
  }
  @vjp(log_inv_logit_diff_vjp)
  real my_log_inv_logit_diff(real a, real b) {
    return a - log1p_exp(a) - log1p_exp(b) + log_diff_exp(b, a);
  }

  // container arguments; the int argument is passed along but gets no adjoint
  tuple(matrix, vector) scale_vjp(matrix A, int n, vector v, vector y,
                                  vector dy) {
    return (dy * v', A' * dy);
  }
  @vjp(scale_vjp)
  vector scale(matrix A, int n, vector v) {
    return A * v;
  }

  // the pullback can be defined after the function
  @vjp(square_vjp)
  vector my_square(vector x) {
    return x .* x;
  }
  vector square_vjp(vector x, vector y, vector dy) {
    return 2 * x .* dy;
  }
}
parameters {
  real a;
  real<upper=a> b;
  vector[3] v;
  matrix[3, 3] A;
}
model {
  target += std_normal_lcdf_core(a) + my_log_inv_logit_diff(a, b);
  target += sum(scale(A, 3, v)) + sum(my_square(v));
}
