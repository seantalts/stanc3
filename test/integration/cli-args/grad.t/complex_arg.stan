functions {
  tuple(real, complex) f_vg(complex z) { return (get_real(z), 1); }
  @grad(f_vg)
  real f(complex z);
}
parameters { real x; }
model { target += f(to_complex(x, 0)); }
