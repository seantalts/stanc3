open Middle
open Common
open Analysis_and_optimization

(* ---- Pi-block code generation: emission cases the corpus does not pin ---- *)

(** The rewritten [log_prob] after partial evaluation, then the report. *)
let print_vectorized prog =
  Gensym.reset_danger_use_cautiously ();
  Loop_vectorize.reporting := true;
  let mir = Loop_vectorize.vectorize_loops (Test_utils.mir_of_string prog) in
  let mir = Optimize.partial_evaluation mir in
  List.iter
    (Fmt.pr "@[<v>%a@]@." (Program.pp_fun_def Stmt.Located.pp))
    mir.functions_block;
  Fmt.pr "@[<v>%a@]@." (Fmt.list ~sep:Fmt.cut Stmt.Located.pp) mir.log_prob;
  print_string (String.concat "" (Loop_vectorize.loop_reports ()))

let%expect_test "Loop vectorization: an affine offset shifts the slice" =
  print_vectorized
    {|
      data { int N; vector[N] x; }
      model {
        vector[N + 1] a;
        a[1] = 0;
        for (n in 1:N) {
          a[n + 1] = x[n];
        }
      }
    |};
  [%expect
    {|
    {
      data int a_1dim__ = (N + 1);
      FnValidateSize__("a", "N + 1", a_1dim__);
      vector[a_1dim__] a;
      a[1] = promote(0, real, var);
      if((N >= 1)) {
        a[2:(N + 1)] = x;
      }
    }
    loop at 'string', line 6, column 8 to line 8, column 9  (n in 1:N)
      S0  a[(n + 1)] = x[n];   hoisted
      edges: none
      blocks: [S0]
    |}]

let%expect_test "Loop vectorization: a symbolic offset shifts both bounds" =
  print_vectorized
    {|
      data { int N; int k; vector[N] x; }
      model {
        vector[N + k] v;
        for (n in 1:N) {
          v[n + k] = x[n];
        }
      }
    |};
  [%expect
    {|
    {
      data int v_1dim__ = (N + k);
      FnValidateSize__("v", "N + k", v_1dim__);
      vector[v_1dim__] v;
      if((N >= 1)) {
        v[(1 + k):(N + k)] = x;
      }
    }
    loop at 'string', line 5, column 8 to line 7, column 9  (n in 1:N)
      S0  v[(n + k)] = x[n];   hoisted
      edges: none
      blocks: [S0]
    |}]

let%expect_test "Loop vectorization: a self anti-dependence is one statement" =
  print_vectorized
    {|
      data { int N; vector[N] x; }
      model {
        vector[N] a = x;
        for (n in 1:(N - 1)) {
          a[n] = a[n + 1] + 1;
        }
      }
    |};
  [%expect
    {|
    {
      FnValidateSize__("a", "N", N);
      vector[N] a;
      a = x;
      if(((N - 1) >= 1)) {
        a[1:(N - 1)] = (a[2:((N - 1) + 1)] + promote(1, real, data));
      }
    }
    loop at 'string', line 5, column 8 to line 7, column 9  (n in 1:(N - 1))
      S0  a[n] = (a[(n + 1)] + promote(1, real, data));   hoisted
      edges: none
      blocks: [S0]
    |}]

let%expect_test "Loop vectorization: a backward anti edge reverses the order" =
  print_vectorized
    {|
      data { int N; vector[N] x; }
      model {
        vector[N + 1] a = rep_vector(0, N + 1);
        vector[N] b;
        for (n in 1:N) {
          b[n] = a[n + 1];
          a[n] = x[n];
        }
      }
    |};
  [%expect
    {|
    {
      data int a_1dim__ = (N + 1);
      FnValidateSize__("a", "N + 1", a_1dim__);
      vector[a_1dim__] a;
      a = rep_vector(promote(0, real, data), (N + 1));
      FnValidateSize__("b", "N", N);
      vector[N] b;
      if((N >= 1)) {
        b[:] = a[2:(N + 1)];
        a[1:N] = x;
      }
    }
    loop at 'string', line 6, column 8 to line 9, column 9  (n in 1:N)
      S0  b[n] = a[(n + 1)];   hoisted
      S1  a[n] = x[n];   hoisted
      edges: S0 -> S1 a d=1 (anti)
      blocks: [S0] [S1]
    |}]

let%expect_test "Loop vectorization: a scalar written every iteration stays" =
  print_vectorized
    {|
      data { int N; vector[N] x; }
      model {
        real t;
        for (n in 1:N) {
          t = x[n];
        }
        target += t;
      }
    |};
  [%expect
    {|
    {
      real t;
      for(n in 1:N) {
        t = x[n];
      }
      target += t;
    }
    loop at 'string', line 5, column 8 to line 7, column 9  (n in 1:N)
      S0  t = x[n];   sequential: no index varies with the loop
      edges: S0 -> S0 t d=* (output)
      blocks: [S0]
    |}]

(* A sum into a scalar is an accumulator, so the graph has no edge, but the
   statement is refused until the reductions PR emits the sum. *)
let%expect_test "Loop vectorization: a scalar sum is refused as a reduction" =
  print_vectorized
    {|
      data { int N; vector[N] x; }
      model {
        real s = 0;
        for (n in 1:N) {
          s += x[n];
        }
        target += s;
      }
    |};
  [%expect
    {|
    {
      real s;
      s = promote(0, real, var);
      for(n in 1:N) {
        s = (s + x[n]);
      }
      target += s;
    }
    loop at 'string', line 5, column 8 to line 7, column 9  (n in 1:N)
      S0  s = (s + x[n]);   sequential: a reduction into s
      edges: none
      blocks: [S0]
    |}]

let%expect_test "Loop vectorization: a loop with no iterations runs nothing" =
  print_vectorized
    {|
      parameters { real mu; }
      model {
        for (i in 3:1) target += normal_lpdf(mu | 1, 2);
      }
    |};
  [%expect
    {|
    real mu;
    {
      if(0) {
        target += (-1 * normal_lpdf(mu, promote(1, real, data),
                                    promote(2, real, data)));
      }
    }
    loop at 'string', line 4, column 8 to column 56  (i in 3:1)
      S0  target += normal_lpdf(mu, promote(1, real, data), promote(2, real, data));   hoisted
      edges: none
      blocks: [S0]
    |}]

let%expect_test "Loop vectorization: an inner loop may run no iterations" =
  print_vectorized
    {|
      data { int N; }
      parameters { vector[N] x; }
      model {
        for (i in 1:N) for (j in (i + 2):N) target += normal_lpdf(x[i] | 0, 2);
      }
    |};
  [%expect
    {|
    vector[N] x;
    {
      for(i in 1:N) {
        if((N >= (i + 2))) {
          target += ((N - ((i + 2) - 1)) * normal_lpdf(x[i],
                                                       promote(0, real, data),
                                                       promote(2, real, data)));
        }
      }
    }
    loop at 'string', line 5, column 23 to column 79  (j in (i + 2):N)
      S0  target += normal_lpdf(x[i], promote(0, real, data), promote(2, real, data));   hoisted
      edges: none
      blocks: [S0]
    loop at 'string', line 5, column 8 to column 79  (i in 1:N)
      S0  if((N >= (i + 2))) { target += ((N - ((i + 2) - 1)) * normal_lpdf(x[i], promote(0, real, data), ...   sequential: if statement
      edges: none
      blocks: [S0]
    |}]

let%expect_test "Loop vectorization: a return in the body is a loop exit" =
  print_vectorized
    {|
      functions {
        real f_lp(vector y) {
          for (i in 1:rows(y)) {
            if (y[i] < 0) return 0;
            target += normal_lpdf(y[i] | 0, 1);
          }
          return 1;
        }
        real f_lp(array[] real y) { return 0; }
      }
      data { int N; vector[N] y; }
      parameters { real mu; }
      model {
        real r = f_lp(y + mu);
      }
    |};
  [%expect
    {|
    real f_lp(vector y) {
      {
        for(i in 1:rows(y)) {
          if((y[i] < 0)) return promote(0, real, var);
          target += normal_lpdf(y[i], promote(0, real, data),
                                promote(1, real, data));
        }
        return promote(1, real, var);
      }
    }
    real f_lp(array[] real y) {
      {
        return promote(0, real, var);
      }
    }
    real mu;
    {
      real r;
      r = f_lp((y + mu));
    }
    loop at 'string', line 4, column 10 to line 7, column 11  (i in 1:rows(
    y))
      loop left alone: return in the loop body
    |}]

let%expect_test
    "Loop vectorization: an _lp call that reads target stays in order" =
  print_vectorized
    {|
      functions {
        void foo_lp(real x) { target += 0.1 * target(); }
        void foo_lp(vector x) { }
      }
      data { int N; vector[N] y; }
      parameters { real mu; }
      model {
        for (n in 1:N) {
          foo_lp(y[n]);
          y[n] ~ normal(mu, 1);
        }
      }
    |};
  [%expect
    {|
    void foo_lp(real x) {
      {
        target += (0.1 * target());
      }
    }
    void foo_lp(vector x) {
      {

      }
    }
    real mu;
    {
      for(n in 1:N) {
        foo_lp(y[n]);
        target += normal_lupdf(y[n], mu, promote(1, real, data));
      }
    }
    loop at 'string', line 9, column 8 to line 12, column 9  (n in 1:N)
      S0  foo_lp(y[n]);   sequential: in a dependence cycle
      S1  target += normal_lupdf(y[n], mu, promote(1, real, data));   sequential: in a dependence cycle
      edges: S0 -> S0 target d=* (output); S0 -> S1 target d=* (flow); S0 -> S1 target d=* (anti); S0 -> S1 target d=* (output); S1 -> S0 target d=* (flow); S1 -> S0 target d=* (anti); S1 -> S0 target d=* (output); S1 -> S1 target d=* (output)
      blocks: [S0 S1]cyclic
    |}]

let%expect_test
    "Loop vectorization: a bound read from a container the body writes" =
  print_vectorized
    {|
      transformed data {
        array[4] int three = {3, 3, 3, 3};
        vector[4] w = [1, 2, 3, 4]';
      }
      model {
        array[4] int k = {1, 1, 1, 1};
        vector[4] z = rep_vector(0, 4);
        for (i in k[1]:4) {
          k[i] = three[i];
          z[i] = w[i];
        }
      }
    |};
  [%expect
    {|
    {
      array[int, 4] k;
      k = FnMakeArray__(1, 1, 1, 1);
      vector[4] z;
      z = rep_vector(promote(0, real, data), 4);
      for(i in k[1]:4) {
        k[i] = three[i];
        z[i] = w[i];
      }
    }
    loop at 'string', line 9, column 8 to line 12, column 9  (i in k[1]:4)
      loop left alone: loop bound variable k is written in the body
    |}]

let%expect_test
    "Loop vectorization: a local declared in the body stays in the loop" =
  print_vectorized
    {|
      data { int N; vector[N] y; }
      model {
        vector[N] z;
        for (i in 1:N) {
          real t;
          z[i] = y[i] + t;
        }
      }
    |};
  [%expect
    {|
    {
      FnValidateSize__("z", "N", N);
      vector[N] z;
      for(i in 1:N) {
        real t;
        z[i] = (y[i] + t);
      }
    }
    loop at 'string', line 5, column 8 to line 8, column 9  (i in 1:N)
      S0  real t;   sequential: in a dependence cycle
      S1  z[i] = (y[i] + t);   sequential: in a dependence cycle
      edges: S0 -> S0 t d=* (output); S0 -> S1 t d=* (flow); S1 -> S0 t d=* (anti)
      blocks: [S0 S1]cyclic
    |}]

let%expect_test "Loop vectorization: no report is kept unless requested" =
  Loop_vectorize.reporting := false;
  let (_ : Program.Typed.t) =
    Loop_vectorize.vectorize_loops
      (Test_utils.mir_of_string
         {|
           data { int N; vector[N] x; }
           model { vector[N] a; for (n in 1:N) a[n] = x[n]; }
         |})
  in
  Fmt.pr "%d reports@." (List.length (Loop_vectorize.loop_reports ()));
  [%expect {| 0 reports |}]
