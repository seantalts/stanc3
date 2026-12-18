open Std
open Std.Sexp_conv
open Analysis_and_optimization.Optimize
open Middle
open Common
open Analysis_and_optimization.Mir_utils
open Analysis_and_optimization.Dataflow_types

let reset_and_mir_of_string s =
  Gensym.reset_danger_use_cautiously ();
  Test_utils.mir_of_string s

(** Compile through the stanc driver with [overrides] applied to O0, the same as
    running [stanc -f<pass> -fno-<pass> ...] on the program. *)
let reset_and_mir_with_overrides optimization_overrides s =
  Gensym.reset_danger_use_cautiously ();
  let debug_settings =
    {Driver.Flags.default.debug_settings with optimization_overrides} in
  Test_utils.compile_mir s {Driver.Flags.default with debug_settings}

(** Compile through the stanc driver with only [passes] enabled, the same as
    running [stanc -f<pass> ...] on the program. *)
let reset_and_mir_with_passes passes =
  reset_and_mir_with_overrides
    (List.filter_map
       ~f:(fun pass -> List.assoc_opt pass optimization_flags)
       passes)

let print_log_prob (mir : Program.Typed.t) =
  Fmt.str "@[<v>%a@]" Fmt.(list ~sep:cut Stmt.Located.pp) mir.log_prob
  |> print_endline

let%expect_test "only the requested passes run" =
  reset_and_mir_with_passes ["inlining"]
    {|
      functions {
        real add_one(real x) { return x + 1; }
      }
      model {
        real unused = 5;
        target += add_one(2.0);
      }
      |}
  |> print_log_prob;
  [%expect
    {|
    {
      real unused;
      unused = promote(5, real, var);
      data real inline_add_one_return3__;
      {
        inline_add_one_return3__ = (2.0 + promote(1, real, data));
      }
      target += inline_add_one_return3__;
    }
    |}]

let%expect_test "map_rec_stmt_loc" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print(24);
        if (13) {
          print(244);
          if (24) {
            print(24);
          }
        }
      }
      |}
  in
  let f = function
    | Stmt.Pattern.NRFunApp (CompilerInternal FnPrint, [s]) ->
        Stmt.Pattern.NRFunApp (CompilerInternal FnPrint, [s; s])
    | x -> x in
  let mir = Program.map Fun.id (map_rec_stmt_loc f) Fun.id mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          FnPrint__(24, 24);
          if(13) {
            FnPrint__(244, 244);
            if(24) {
              FnPrint__(24, 24);
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "map_rec_state_stmt_loc" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print(24);
        if (13) {
          print(244);
          if (24) {
            print(24);
          }
        }
      }
      |}
  in
  let f i = function
    | Stmt.Pattern.NRFunApp (CompilerInternal FnPrint, [s]) ->
        Stmt.Pattern.(NRFunApp (CompilerInternal FnPrint, [s; s]), i + 1)
    | x -> (x, i) in
  let mir_stmt, num =
    (map_rec_state_stmt_loc f 0)
      Stmt.{pattern= SList mir.log_prob; meta= Location_span.empty} in
  let mir = {mir with log_prob= [mir_stmt]} in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  print_endline (Int.to_string num);
  [%expect
    {|
      log_prob {
        {
          FnPrint__(24, 24);
          if(13) {
            FnPrint__(244, 244);
            if(24) {
              FnPrint__(24, 24);
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      }



      3 |}]

let%expect_test "inline functions" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void f(int x, matrix y) {
          print(x);
          print(y);
        }
        real g(int z) {
          return z^2;
        }
      }
      model {
        f(3, [[3,2],[4,6]]);
        reject(g(53));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      void f(int x, matrix y) {
        {
          FnPrint__(x);
          FnPrint__(y);
        }
      }
      real g(int z) {
        {
          return promote((z ^ 2), real, var);
        }
      }
    }



    log_prob {
      {
        data matrix[0, 0] inline_f_y_arg1__;
        inline_f_y_arg1__ = FnMakeRowVec__(FnMakeRowVec__(promote(3, real, data),
                                                          promote(2, real, data)),
                                           FnMakeRowVec__(promote(4, real, data),
                                                          promote(6, real, data)));
        {
          FnPrint__(3);
          FnPrint__(inline_f_y_arg1__);
        }
        data real inline_g_return3__;
        {
          inline_g_return3__ = promote((53 ^ 2), real, data);
        }
        FnReject__(inline_g_return3__);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline functions 2" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void f() {
        }
        void g() {
          f();
        }
      }
      generated quantities {
        g();
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      void f() {
        {

        }
      }
      void g() {
        {
          f();
        }
      }
    }





    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
      {
        {

        }
      }
    }
    |}]

let%expect_test "list collapsing" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void f(int x, matrix y) {
          print(x);
          print(y);
        }
        real g(int z) {
          return z^2;
        }
      }
      model {
        f(3, [[3,2],[4,6]]);
        reject(g(53));
      }
      |}
  in
  let mir = function_inlining mir in
  let mir = list_collapsing mir in
  print_s [%sexp (mir : Middle.Program.Typed.t)];
  [%expect
    {|
    ((functions_block
      (((fdrt Void) (fdname f) (fdsuffix FnPlain)
        (fdargs ((AutoDiffable x UInt) (AutoDiffable y UMatrix)))
        (fdannotations ())
        (fdbody
         (((pattern
            (Block
             (((pattern
                (NRFunApp (CompilerInternal FnPrint)
                 (((pattern (Var x))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (meta <opaque>))
              ((pattern
                (NRFunApp (CompilerInternal FnPrint)
                 (((pattern (Var y))
                   (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
               (meta <opaque>)))))
           (meta <opaque>))))
        (fdloc <opaque>))
       ((fdrt (ReturnType UReal)) (fdname g) (fdsuffix FnPlain)
        (fdargs ((AutoDiffable z UInt))) (fdannotations ())
        (fdbody
         (((pattern
            (Block
             (((pattern
                (Return
                 (((pattern
                    (Promotion
                     ((pattern
                       (FunApp (Operator Pow)
                        (((pattern (Var z))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                     UReal AutoDiffable))
                   (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
               (meta <opaque>)))))
           (meta <opaque>))))
        (fdloc <opaque>))))
     (input_vars ()) (prepare_data ())
     (log_prob
      (((pattern
         (Block
          (((pattern
             (Decl (decl_adtype DataOnly) (decl_id inline_f_y_arg1__)
              (decl_type
               (Sized
                (SMatrix AoS
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (initialize Uninit) (decl_annotations ())))
            (meta <opaque>))
           ((pattern
             (Assignment ((LVariable inline_f_y_arg1__) ()) UMatrix
              ((pattern
                (FunApp (CompilerInternal FnMakeRowVec)
                 (((pattern
                    (FunApp (CompilerInternal FnMakeRowVec)
                     (((pattern
                        (Promotion
                         ((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         UReal DataOnly))
                       (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern
                        (Promotion
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         UReal DataOnly))
                       (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern
                    (FunApp (CompilerInternal FnMakeRowVec)
                     (((pattern
                        (Promotion
                         ((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         UReal DataOnly))
                       (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern
                        (Promotion
                         ((pattern (Lit Int 6))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         UReal DataOnly))
                       (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
               (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
            (meta <opaque>))
           ((pattern
             (Block
              (((pattern
                 (NRFunApp (CompilerInternal FnPrint)
                  (((pattern (Lit Int 3))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                (meta <opaque>))
               ((pattern
                 (NRFunApp (CompilerInternal FnPrint)
                  (((pattern (Var inline_f_y_arg1__))
                    (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
                (meta <opaque>)))))
            (meta <opaque>))
           ((pattern
             (Decl (decl_adtype DataOnly) (decl_id inline_g_return3__)
              (decl_type (Sized SReal)) (initialize Uninit)
              (decl_annotations ())))
            (meta <opaque>))
           ((pattern
             (Block
              (((pattern
                 (Assignment ((LVariable inline_g_return3__) ()) UReal
                  ((pattern
                    (Promotion
                     ((pattern
                       (FunApp (Operator Pow)
                        (((pattern (Lit Int 53))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                     UReal DataOnly))
                   (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                (meta <opaque>)))))
            (meta <opaque>))
           ((pattern
             (NRFunApp (CompilerInternal FnReject)
              (((pattern (Var inline_g_return3__))
                (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
            (meta <opaque>)))))
        (meta <opaque>))))
     (reverse_mode_log_prob ())
     (generate_quantities
      (((pattern
         (IfElse
          ((pattern
            (FunApp (Operator PNot)
             (((pattern
                (EOr
                 ((pattern (Var emit_transformed_parameters__))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var emit_generated_quantities__))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Return ())) (meta <opaque>)) ()))
        (meta <opaque>))
       ((pattern
         (IfElse
          ((pattern
            (FunApp (Operator PNot)
             (((pattern (Var emit_generated_quantities__))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Return ())) (meta <opaque>)) ()))
        (meta <opaque>))))
     (transform_inits ()) (unconstrain_array ()) (output_vars ()) (prog_name "")
     (prog_path ""))
    |}]

let%expect_test "recursive functions" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int fib(int n) {
          if (n == 0 || n == 1) {
            return n;
          }
          return fib(n - 1) + fib(n - 2);
        }
      }
      model {
        reject(fib(5));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int fib(int n) {
        {
          if((n == 0) || (n == 1)) {
            return n;
          }
          return (fib((n - 1)) + fib((n - 2)));
        }
      }
    }



    log_prob {
      {
        int inline_fib_return1__;
        data int inline_fib_early_ret_check2__;
        inline_fib_early_ret_check2__ = 0;
        for(inline_fib_iterator3__ in 1:1) {
          if((5 == 0) || (5 == 1)) {
            inline_fib_early_ret_check2__ = 1;
            inline_fib_return1__ = 5;
            break;
          }
          inline_fib_early_ret_check2__ = 1;
          inline_fib_return1__ = (fib((5 - 1)) + fib((5 - 2)));
          break;
        }
        FnReject__(inline_fib_return1__);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "do not try to inline extern functions" =
  let mir =
    reset_and_mir_of_string
      {|
            functions {
              int fib(int n);
            }
            model {
              reject(fib(5));
            }
            |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      extern int fib(int n);
    }



    log_prob {
      {
        FnReject__(fib(5));
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in for loop" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return z + 24;
        }
      }
      model {
        for (i in f(2) : g(3)) print("body");
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (z + 24);
        }
      }
    }



    log_prob {
      {
        int inline_f_return1__;
        int inline_g_return3__;
        {
          FnPrint__("f");
          inline_f_return1__ = 42;
        }
        {
          data int i = (inline_f_return1__ - 1);
          while(1) {
            i = (i + 1);
            {
              FnPrint__("g");
              inline_g_return3__ = (3 + 24);
            }
            if((i <= inline_g_return3__)) ; else break;
            {
              FnPrint__("body");
            }
          }
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

(* TODO: check test results from here *)

let%expect_test "inline function in for loop 2" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return f(z) + 24;
        }
      }
      model {
        for (i in f(2) : g(3)) print("body");
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (f(z) + 24);
        }
      }
    }



    log_prob {
      {
        int inline_f_return1__;
        int inline_g_return3__;
        {
          FnPrint__("f");
          inline_f_return1__ = 42;
        }
        {
          data int i = (inline_f_return1__ - 1);
          while(1) {
            i = (i + 1);
            {
              FnPrint__("g");
              int inline_f_return4__;
              {
                FnPrint__("f");
                inline_f_return4__ = 42;
              }
              inline_g_return3__ = (inline_f_return4__ + 24);
            }
            if((i <= inline_g_return3__)) ; else break;
            {
              FnPrint__("body");
            }
          }
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in while loop" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return z + 24;
        }
      }
      model {
        while (g(3)) print("body");
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (z + 24);
        }
      }
    }



    log_prob {
      {
        int inline_g_return1__;
        while(1) {
          {
            FnPrint__("g");
            inline_g_return1__ = (3 + 24);
          }
          if(inline_g_return1__) ; else break;
          FnPrint__("body");
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in while condition, body continues" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int g(int z) {
          return z * 1;
        }
      }
      model {
        int i = 0;
        while (g(i) < 3) {
          i += 1;
          if (i < 10) continue;
        }
        print(i);
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int g(int z) {
        {
          return (z * 1);
        }
      }
    }



    log_prob {
      {
        int i;
        i = 0;
        int inline_g_return1__;
        while(1) {
          {
            inline_g_return1__ = (i * 1);
          }
          if((inline_g_return1__ < 3)) ; else break;
          {
            i = (i + 1);
            if((i < 10)) continue;
          }
        }
        FnPrint__(i);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in for loop bound, body continues" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int g(int z) {
          return z * 1;
        }
      }
      model {
        int n = 5;
        int c = 0;
        for (i in 1:g(n)) {
          n -= 1;
          c += 1;
          if (c > 0) continue;
        }
        print(c);
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int g(int z) {
        {
          return (z * 1);
        }
      }
    }



    log_prob {
      {
        int n;
        n = 5;
        int c;
        c = 0;
        int inline_g_return1__;
        {
          data int i = (1 - 1);
          while(1) {
            i = (i + 1);
            {
              inline_g_return1__ = (n * 1);
            }
            if((i <= inline_g_return1__)) ; else break;
            {
              n = (n - 1);
              c = (c + 1);
              if((c > 0)) continue;
            }
          }
        }
        FnPrint__(c);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in if then else" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return z + 24;
        }
      }
      model {
        if (g(3)) print("body");
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (z + 24);
        }
      }
    }



    log_prob {
      {
        int inline_g_return1__;
        {
          FnPrint__("g");
          inline_g_return1__ = (3 + 24);
        }
        if(inline_g_return1__) FnPrint__("body");
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in ternary if " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return z + 24;
        }
        int h(int z) {
          print("h");
          return z + 4;
        }
      }
      model {
        print(f(2) ? g(3) : h(4));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (z + 24);
        }
      }
      int h(int z) {
        {
          FnPrint__("h");
          return (z + 4);
        }
      }
    }



    log_prob {
      {
        int inline_f_return1__;
        int inline_g_return3__;
        int inline_h_return5__;
        {
          FnPrint__("f");
          inline_f_return1__ = 42;
        }
        if(inline_f_return1__) {
          {
            FnPrint__("g");
            inline_g_return3__ = (3 + 24);
          }
        } else {
          {
            FnPrint__("h");
            inline_h_return5__ = (4 + 4);
          }
        }
        FnPrint__((inline_f_return1__ ? inline_g_return3__ : inline_h_return5__));
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function multiple returns " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          if (2) {
            print("f");
            return 42;
          }
          return 6;
        }
      }
      model {
        print(f(2));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          if(2) {
            FnPrint__("f");
            return 42;
          }
          return 6;
        }
      }
    }



    log_prob {
      {
        int inline_f_return1__;
        data int inline_f_early_ret_check2__;
        inline_f_early_ret_check2__ = 0;
        for(inline_f_iterator3__ in 1:1) {
          if(2) {
            FnPrint__("f");
            inline_f_early_ret_check2__ = 1;
            inline_f_return1__ = 42;
            break;
          }
          inline_f_early_ret_check2__ = 1;
          inline_f_return1__ = 6;
          break;
        }
        FnPrint__(inline_f_return1__);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function return inside while" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real f(real x) {
          while (x < -1) {
            return -4 * x;
          }
          return x + 7;
        }
      }
      model {
        print(f(-1.6));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      real f(real x) {
        {
          while((x < -(1))) {
            return (promote(-(4), real, data) * x);
          }
          return (x + promote(7, real, data));
        }
      }
    }



    log_prob {
      {
        data real inline_f_x_arg2__;
        data real inline_f_return1__;
        inline_f_x_arg2__ = -(1.6);
        data int inline_f_early_ret_check3__;
        inline_f_early_ret_check3__ = 0;
        for(inline_f_iterator4__ in 1:1) {
          while((inline_f_x_arg2__ < -(1))) {
            inline_f_early_ret_check3__ = 1;
            inline_f_return1__ = (promote(-(4), real, data) * inline_f_x_arg2__);
            break;
          }
          if(inline_f_early_ret_check3__) break;
          inline_f_early_ret_check3__ = 1;
          inline_f_return1__ = (inline_f_x_arg2__ + promote(7, real, data));
          break;
        }
        FnPrint__(inline_f_return1__);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function indices " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print(z);
          return 42;
        }
      }
      model {
        array[2, 2] int a;
        print(a[f(1), f(2)]);
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__(z);
          return 42;
        }
      }
    }



    log_prob {
      {
        array[array[int, 2], 2] a;
        int inline_f_return3__;
        int inline_f_return1__;
        {
          FnPrint__(2);
          inline_f_return3__ = 42;
        }
        {
          FnPrint__(1);
          inline_f_return1__ = 42;
        }
        FnPrint__(a[inline_f_return1__, inline_f_return3__]);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function and " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print(z);
          return 42;
        }
      }
      model {
        print(f(1) && f(2));
      }
      |}
  in
  (* TODO: these declarations are still in the wrong place *)
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__(z);
          return 42;
        }
      }
    }



    log_prob {
      {
        int inline_f_return1__;
        int inline_f_return3__;
        {
          FnPrint__(1);
          inline_f_return1__ = 42;
        }
        if(inline_f_return1__) {
          {
            FnPrint__(2);
            inline_f_return3__ = 42;
          }
        }
        FnPrint__(inline_f_return1__ && inline_f_return3__);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function or " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print(z);
          return 42;
        }
      }
      model {
        print(f(1) || f(2));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__(z);
          return 42;
        }
      }
    }



    log_prob {
      {
        int inline_f_return1__;
        int inline_f_return3__;
        {
          FnPrint__(1);
          inline_f_return1__ = 42;
        }
        if(inline_f_return1__) ; else {
          {
            FnPrint__(2);
            inline_f_return3__ = 42;
          }
        }
        FnPrint__(inline_f_return1__ || inline_f_return3__);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "ad-levels after inlining a function that returns a tuple" =
  let mir =
    reset_and_mir_with_passes
      ["inlining"; "copy-propagation"; "ad-levels"]
      {|
functions {
  tuple(real, real) f(real a) {
    return (a, a);
  }
}
parameters {
  real mu;
}
model {
  tuple(real, real) t = f(mu);
  target += -0.5 * t.2 ^ 2;
}
      |}
  in
  print_log_prob mir;
  [%expect
    {|
    real mu = (FnReadParam(constrain Identity)(dims())(mem_pattern AoS))__();
    {
      tuple_ad(var, var)tuple(real, real) t;
      tuple_ad(var, var)tuple(real, real) inline_f_return3__;
      {
        inline_f_return3__ = FnMakeTuple__(mu, mu);
      }
      t = inline_f_return3__;
      target += (-(0.5) * (inline_f_return3__.2 ^ 2));
    }
    |}]

let%expect_test "unroll nested loop" =
  let mir =
    reset_and_mir_of_string
      {|      model {
                for (i in 1:2)
                  for (j in 3:4)
                    print(i, j);
                   }
      |}
  in
  let mir = static_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          {
            {
              FnPrint__(1, 3);
            }
            {
              FnPrint__(1, 4);
            }
          }
          {
            {
              FnPrint__(2, 3);
            }
            {
              FnPrint__(2, 4);
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "unroll nested loop 2" =
  let mir =
    reset_and_mir_of_string
      {|      model {
                for (i in 1:2)
                  for (j in i:4)
                    for (k in j:9)
                       print(i, j, k);
                   }
      |}
  in
  let mir = static_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          {
            {
              {
                FnPrint__(1, 1, 1);
              }
              {
                FnPrint__(1, 1, 2);
              }
              {
                FnPrint__(1, 1, 3);
              }
              {
                FnPrint__(1, 1, 4);
              }
              {
                FnPrint__(1, 1, 5);
              }
              {
                FnPrint__(1, 1, 6);
              }
              {
                FnPrint__(1, 1, 7);
              }
              {
                FnPrint__(1, 1, 8);
              }
              {
                FnPrint__(1, 1, 9);
              }
            }
            {
              {
                FnPrint__(1, 2, 2);
              }
              {
                FnPrint__(1, 2, 3);
              }
              {
                FnPrint__(1, 2, 4);
              }
              {
                FnPrint__(1, 2, 5);
              }
              {
                FnPrint__(1, 2, 6);
              }
              {
                FnPrint__(1, 2, 7);
              }
              {
                FnPrint__(1, 2, 8);
              }
              {
                FnPrint__(1, 2, 9);
              }
            }
            {
              {
                FnPrint__(1, 3, 3);
              }
              {
                FnPrint__(1, 3, 4);
              }
              {
                FnPrint__(1, 3, 5);
              }
              {
                FnPrint__(1, 3, 6);
              }
              {
                FnPrint__(1, 3, 7);
              }
              {
                FnPrint__(1, 3, 8);
              }
              {
                FnPrint__(1, 3, 9);
              }
            }
            {
              {
                FnPrint__(1, 4, 4);
              }
              {
                FnPrint__(1, 4, 5);
              }
              {
                FnPrint__(1, 4, 6);
              }
              {
                FnPrint__(1, 4, 7);
              }
              {
                FnPrint__(1, 4, 8);
              }
              {
                FnPrint__(1, 4, 9);
              }
            }
          }
          {
            {
              {
                FnPrint__(2, 2, 2);
              }
              {
                FnPrint__(2, 2, 3);
              }
              {
                FnPrint__(2, 2, 4);
              }
              {
                FnPrint__(2, 2, 5);
              }
              {
                FnPrint__(2, 2, 6);
              }
              {
                FnPrint__(2, 2, 7);
              }
              {
                FnPrint__(2, 2, 8);
              }
              {
                FnPrint__(2, 2, 9);
              }
            }
            {
              {
                FnPrint__(2, 3, 3);
              }
              {
                FnPrint__(2, 3, 4);
              }
              {
                FnPrint__(2, 3, 5);
              }
              {
                FnPrint__(2, 3, 6);
              }
              {
                FnPrint__(2, 3, 7);
              }
              {
                FnPrint__(2, 3, 8);
              }
              {
                FnPrint__(2, 3, 9);
              }
            }
            {
              {
                FnPrint__(2, 4, 4);
              }
              {
                FnPrint__(2, 4, 5);
              }
              {
                FnPrint__(2, 4, 6);
              }
              {
                FnPrint__(2, 4, 7);
              }
              {
                FnPrint__(2, 4, 8);
              }
              {
                FnPrint__(2, 4, 9);
              }
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "unroll nested loop 3" =
  let mir =
    reset_and_mir_of_string
      {|      model {
                for (i in 1:2)
                  for (j in i:4)
                    for (k in j:i+j)
                       print(i, j, k);
                   }
      |}
  in
  let mir = static_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          {
            {
              {
                FnPrint__(1, 1, 1);
              }
              {
                FnPrint__(1, 1, 2);
              }
            }
            {
              {
                FnPrint__(1, 2, 2);
              }
              {
                FnPrint__(1, 2, 3);
              }
            }
            {
              {
                FnPrint__(1, 3, 3);
              }
              {
                FnPrint__(1, 3, 4);
              }
            }
            {
              {
                FnPrint__(1, 4, 4);
              }
              {
                FnPrint__(1, 4, 5);
              }
            }
          }
          {
            {
              {
                FnPrint__(2, 2, 2);
              }
              {
                FnPrint__(2, 2, 3);
              }
              {
                FnPrint__(2, 2, 4);
              }
            }
            {
              {
                FnPrint__(2, 3, 3);
              }
              {
                FnPrint__(2, 3, 4);
              }
              {
                FnPrint__(2, 3, 5);
              }
            }
            {
              {
                FnPrint__(2, 4, 4);
              }
              {
                FnPrint__(2, 4, 5);
              }
              {
                FnPrint__(2, 4, 6);
              }
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "unroll nested loop with break" =
  let mir =
    reset_and_mir_of_string
      {|      model {
                for (i in 1:2)
                  for (j in 3:4) {
                    print(i);
                    break;
                  }
              }
      |}
  in
  let mir = static_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          {
            for(j in 3:4) {
              FnPrint__(1);
              break;
            }
          }
          {
            for(j in 3:4) {
              FnPrint__(2);
              break;
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "constant propagation" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        int i;
        i = 42;
        int j;
        j = 2 + i;
      }
      model {
        for (x in 1:i) {
          print(i + j);
        }
      }
      |}
  in
  let mir = constant_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    prepare_data {
      data int i;
      i = 42;
      data int j;
      j = (2 + 42);
    }

    log_prob {
      {
        for(x in 1:42) {
          FnPrint__((42 + 44));
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    } |}]

let%expect_test "constant propagation, local scope" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        int i;
        i = 42;
        {
          int j;
          j = 2;
        }
      }
      model {
        int j;
        for (x in 1:i) {
          print(i + j);
        }
      }
      |}
  in
  let mir = constant_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    prepare_data {
      data int i;
      i = 42;
      {
        data int j;
        j = 2;
      }
    }

    log_prob {
      {
        int j;
        for(x in 1:42) {
          FnPrint__((42 + j));
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    } |}]

let%expect_test "constant propagation, model block local scope" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        i = 42;
        int j;
        j = 2;
      }
      generated quantities {
        int i;
        int j;
        for (x in 1:i) {
          print(i + j);
        }
      }
      |}
  in
  let mir = constant_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        int i;
        i = 42;
        int j;
        j = 2;
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
      data int i;
      data int j;
      for(x in 1:i) {
        FnPrint__((i + j));
      }
    }


    output_vars {
      generated_quantities int i; //int
      generated_quantities int j; //int
    } |}]

let%expect_test "expression propagation" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        int i;
        int j;
        j = 2 + i;
      }
      model {
        for (x in 1:i) {
          print(i + j);
        }
      }
      |}
  in
  let mir = expression_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      prepare_data {
        data int i;
        data int j;
        j = (2 + i);
      }

      log_prob {
        {
          for(x in 1:i) {
            FnPrint__((i + (2 + i)));
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "copy propagation" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        int j;
        j = i;
        int k;
        k = 2 * j;
        for (x in 1:i) {
          print(i + j + k);
        }
      }
      |}
  in
  let mir = copy_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          int i;
          int j;
          j = i;
          int k;
          k = (2 * i);
          for(x in 1:i) {
            FnPrint__(((i + i) + k));
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "copy propagation after assigning a global" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        real x;
        real y;
      }
      generated quantities {
        real a = x;
        real b;
        {
          real c = a;
          a = y;
          b = c;
        }
      }
      |}
  in
  let mir = copy_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    input_vars {
      real x;
      real y;
    }

    prepare_data {
      data real x;
      data real y;
    }



    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
      data real a;
      a = x;
      data real b;
      {
        data real c;
        c = a;
        a = y;
        b = c;
      }
    }


    output_vars {
      generated_quantities real a; //real
      generated_quantities real b; //real
    }
    |}]

let%expect_test
    "copy propagation of data into a ternary branch keeps the promotion" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        vector[2] dv;
        int c;
      }
      parameters {
        vector[2] v;
      }
      model {
        vector[2] x = dv;
        target += normal_lpdf(c ? x : v | 0, 1);
      }
      |}
  in
  copy_propagation mir |> print_log_prob;
  [%expect
    {|
    vector[2] v;
    {
      vector[2] x;
      x = dv;
      target += normal_lpdf((c ? promote(dv, real, var) : v),
                            promote(0, real, data), promote(1, real, data));
    }
    |}]

let%expect_test "dead code elimination" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        array[2] int i;
        i[1] = 2;
        i = {3, 2};
        array[2] int j;
        j = {3, 2};
        j[1] = 2;
      }
      model {
        print(i);
        print(j);
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      prepare_data {
        data array[int, 2] i;
        i[1] = 2;
        i = FnMakeArray__(3, 2);
        data array[int, 2] j;
        j = FnMakeArray__(3, 2);
        j[1] = 2;
      }

      log_prob {
        {
          FnPrint__(i);
          FnPrint__(j);
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination decl" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        i = 4;
      }
      generated quantities {
        {
          int i;
          print(i);
        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          int i;
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
        {
          data int i;
          FnPrint__(i);
        }
      } |}]

let%expect_test
    "dead code elimination sweeps the model block once, as it does a function \
     body" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void f(real x) {
          real a;
          a = x;
          real b;
          b = a;
        }
      }
      parameters {
        real x;
      }
      model {
        real a;
        a = x;
        real b;
        b = a;
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      functions {
        void f(real x) {
          {
            real a;
            a = x;
            real b;
          }
        }
      }



      log_prob {
        real x;
        {
          real a;
          a = x;
          real b;
        }
      }


      generate_quantities {
        data real x;
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      }


      output_vars {
        parameters real x; //real
      } |}]

let%expect_test "dead code elimination, for loop" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        print(i);
        for (j in 3:5);
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          int i;
          FnPrint__(i);
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination, while loop" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        print(i);
        while (0) {
          print(13);
        };
        while (1) {
        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          int i;
          FnPrint__(i);
          while(1) ;
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination, if then" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        print(i);
        if (1) {
          print("hello");
        } else {
          print("goodbye");
        }
        if (0) {
          print("hello");
        } else {
          print("goodbye");
        }
        if (i) {

        } else {

        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          int i;
          FnPrint__(i);
          {
            FnPrint__("hello");
          }
          {
            FnPrint__("goodbye");
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination, nested" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        print(i);
        for (j in 3:5) {
          for (k in 34:2);
        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          int i;
          FnPrint__(i);
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination, real zero if (direct MIR)" =
  (* Construct MIR directly because Stan's type checker rejects real in
     if-conditions, but optimization passes can produce Lit(Real, "0.") there.
     Expr.Helpers.float 0.0 produces Lit(Real, "0.") via Float.to_string. *)
  let mir = reset_and_mir_of_string {|
      model {}
      |} in
  let real_zero = Expr.Helpers.float 0.0 in
  let print_hello =
    Stmt.
      { pattern= NRFunApp (CompilerInternal FnPrint, [Expr.Helpers.str "hello"])
      ; meta= Location_span.empty } in
  let print_goodbye =
    Stmt.
      { pattern=
          NRFunApp (CompilerInternal FnPrint, [Expr.Helpers.str "goodbye"])
      ; meta= Location_span.empty } in
  let mir =
    { mir with
      Middle.Program.log_prob=
        [ Stmt.
            { pattern= IfElse (real_zero, print_hello, Some print_goodbye)
            ; meta= Location_span.empty } ] } in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        FnPrint__("goodbye");
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination, real zero while (direct MIR)" =
  let mir = reset_and_mir_of_string {|
      model {}
      |} in
  let real_zero = Expr.Helpers.float 0.0 in
  let print_hello =
    Stmt.
      { pattern= NRFunApp (CompilerInternal FnPrint, [Expr.Helpers.str "hello"])
      ; meta= Location_span.empty } in
  let mir =
    { mir with
      Middle.Program.log_prob=
        [ Stmt.
            {pattern= While (real_zero, print_hello); meta= Location_span.empty}
        ] } in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination, real zero if no else (direct MIR)" =
  (* Test Lit(Real, "0.") in if with no else branch *)
  let mir = reset_and_mir_of_string {|
      model {}
      |} in
  let real_zero = Expr.Helpers.float 0.0 in
  let print_hello =
    Stmt.
      { pattern= NRFunApp (CompilerInternal FnPrint, [Expr.Helpers.str "hello"])
      ; meta= Location_span.empty } in
  let mir =
    { mir with
      Middle.Program.log_prob=
        [ Stmt.
            { pattern= IfElse (real_zero, print_hello, None)
            ; meta= Location_span.empty } ] } in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "partial evaluation" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        if (1 > 2) {
          int i;
          print(1+2);
          print(i + (1+2));
          print(log(1-i));
        }
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          if(0) {
            int i;
            FnPrint__(3);
            FnPrint__((i + 3));
            FnPrint__(log((1 - i)));
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "partial evaluate reject" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x = 5 %/% 0;
      }
      |} in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          int x;
          FnReject__("Integer division by zero");
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "partial evaluate reject in a size keeps the declaration" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        int n;
      }
      model {
        if (n < 0) {
          vector[5 %/% 0] v;
          print(v);
        }
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    input_vars {
      int n;
    }

    prepare_data {
      data int n;
    }

    log_prob {
      {
        if((n < 0)) {
          data int v_1dim__ = (5 %/% 0);
          FnValidateSize__("v", "5 %/% 0", v_1dim__);
          vector[v_1dim__] v;
          FnPrint__(v);
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "partial evaluation keeps integer arithmetic integer" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        int d;
        int i;
        int j;
        array[10] real x;
      }
      model {
        print(x[d * (i - 1) + j]);
        print(x[1] * x[2] + x[3]);
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    input_vars {
      int d;
      int i;
      int j;
      array[real, 10] x;
    }

    prepare_data {
      data int d;
      data int i;
      data int j;
      data array[real, 10] x;
    }

    log_prob {
      {
        FnPrint__(x[((d * (i - 1)) + j)]);
        FnPrint__(fma(x[1], x[2], x[3]));
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "partial evaluation keeps matrix times log a matrix product" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        matrix[2, 2] A;
        matrix[2, 2] B;
        real x;
      }
      model {
        print(A * log(B));
        print(x * log(B));
        print(A * log(x));
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    input_vars {
      matrix[2, 2] A;
      matrix[2, 2] B;
      real x;
    }

    prepare_data {
      data matrix[2, 2] A;
      data matrix[2, 2] B;
      data real x;
    }

    log_prob {
      {
        FnPrint__((A * log(B)));
        FnPrint__(lmultiply(x, B));
        FnPrint__(lmultiply(A, x));
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "partial evaluation does not fold to a non-finite real" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print(1.0 / 4.0);
        print(1.0 / 0.0);
        print(0.0 / 0.0);
        print(-1e400);
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        FnPrint__(0.25);
        FnPrint__((1.0 / 0.0));
        FnPrint__((0.0 / 0.0));
        FnPrint__(-(1e400));
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "constant propagation does not fold to a non-finite real" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        real b = 1.0 / 0.0;
        print(b);
      }
      |}
  in
  let mir = constant_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        real b;
        b = (1.0 / 0.0);
        FnPrint__(b);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "partial evaluation keeps the bounds of an indexed slice" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        vector[5] v;
        int i;
      }
      model {
        print(v[2:3][3]);
        print(v[2:][i]);
        print(v[:][i]);
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    input_vars {
      vector[5] v;
      int i;
    }

    prepare_data {
      data vector[5] v;
      data int i;
    }

    log_prob {
      {
        FnPrint__(v[2:3][3]);
        FnPrint__(v[2:][i]);
        FnPrint__(v[i]);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "partial evaluation keeps the domain of log and bernoulli_rng" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        real x;
        int n;
      }
      generated quantities {
        print(log(1 - x));
        print(log(1 + x));
        print(log(falling_factorial(x, n)));
        print(log(rising_factorial(x, n)));
        print(bernoulli_rng(inv_logit(x)));
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    input_vars {
      real x;
      int n;
    }

    prepare_data {
      data real x;
      data int n;
    }



    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
      FnPrint__(log((promote(1, real, data) - x)));
      FnPrint__(log((promote(1, real, data) + x)));
      FnPrint__(log(falling_factorial(x, n)));
      FnPrint__(log(rising_factorial(x, n)));
      FnPrint__(bernoulli_rng(inv_logit(x)));
    }
    |}]

let%expect_test "try partially evaluate" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        real x;
        real y;
        vector[2] a;
        vector[2] b;
        print(log(exp(x)-exp(y)));
        print(log(exp(a)-exp(b)));
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          real x;
          real y;
          vector[2] a;
          vector[2] b;
          FnPrint__(log_diff_exp(x, y));
          FnPrint__(log_diff_exp(a, b));
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "partially evaluate with equality check" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        vector[2] x;
        vector[2] y;
        print(dot_product(x, x));
        print(dot_product(x, y));
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          vector[2] x;
          vector[2] y;
          FnPrint__(dot_self(x));
          FnPrint__(dot_product(x, y));
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "partially evaluate functions" =
  let mir =
    reset_and_mir_of_string
      {|
parameters {
    matrix[3, 2] x_matrix;
    matrix[2, 4] y_matrix;
    matrix[4, 2] z_matrix;
    vector[2] x_vector;
    vector[3] y_vector;
    cov_matrix[2] x_cov;
    real theta_u;
    real phi_u;
}
model {
    real theta = 34.;
    real phi = 5.;
    real x;
    int i = 23;
    int j = 32;
    array[3] int y_arr = {32, 2, 35};
    target += +i;
    target += -i;
    target += !i;
    target += +theta;
    target += -theta;
    target += i+j;
    target += i-j;
    target += i*j;
    target += i%/%j;
    target += i==j;
    target += i!=j;
    target += i<j;
    target += i<=j;
    target += i>j;
    target += i>=j;
    target += i && j;
    target += i || j;
    target += theta + phi;
    target += theta - phi;
    target += theta * phi;
    target += theta / phi;
    target += theta == phi;
    target += theta != phi;
    target += theta <= phi;
    target += theta < phi;
    target += theta > phi;
    target += theta >= phi;
    target += theta != 0 && phi != 0;
    target += theta != 0 || phi != 0 ;
    target += bernoulli_lpmf(y_arr| inv_logit(theta + x_matrix * x_vector));
    target += bernoulli_lpmf(y_arr| inv_logit(x_matrix * x_vector + theta));
    target += bernoulli_lpmf(y_arr| inv_logit(x_matrix * x_vector));
    target += bernoulli_lupmf(y_arr| inv_logit(theta + x_matrix * x_vector));
    target += bernoulli_lupmf(y_arr| inv_logit(x_matrix * x_vector + theta));
    target += bernoulli_lupmf(y_arr| inv_logit(x_matrix * x_vector));
    target += bernoulli_logit_lpmf(y_arr| (theta + x_matrix * x_vector));
    target += bernoulli_logit_lpmf(y_arr| (x_matrix * x_vector + theta));
    target += bernoulli_logit_lpmf(y_arr| (x_matrix * x_vector));
    target += bernoulli_logit_lupmf(y_arr| (theta + x_matrix * x_vector));
    target += bernoulli_logit_lupmf(y_arr| (x_matrix * x_vector + theta));
    target += bernoulli_logit_lupmf(y_arr| (x_matrix * x_vector));
    target += bernoulli_lpmf(y_arr| inv_logit(x_vector));
    target += bernoulli_lupmf(y_arr| inv_logit(x_vector));
    target += binomial_lpmf(y_arr| j, inv_logit(x_vector));
    target += binomial_lupmf(y_arr| j, inv_logit(x_vector));
    target += categorical_lpmf(y_arr| softmax(x_vector));
    target += categorical_lupmf(y_arr| softmax(x_vector));
    target += columns_dot_product(x_matrix, x_matrix);
    target += dot_product(x_vector, x_vector);
    target += inv(sqrt(x_vector));
    target += inv(square(x_vector));
    target += log(1 - exp(x_vector));
    target += log(1 - inv_logit(x_vector));
    target += log(1 - x_matrix);
    target += log(1. - exp(x_vector));
    target += log(1. - inv_logit(x_vector));
    target += log(1. - x_matrix);
    target += log(1 + exp(x_vector));
    target += log(1 + x_matrix);
    target += log(abs(determinant(x_matrix)));
    target += log(exp(theta) - exp(theta));
    target += log(falling_factorial(phi, i));
    target += log(rising_factorial(phi, i));
    target += log(inv_logit(theta));
    target += log(softmax(x_vector));
    target += log(sum(exp(x_vector)));
    target += log(exp(theta_u) + exp(phi_u));
    target += multi_normal_lpdf(x_vector| x_vector, inverse(x_cov));
    target += multi_normal_lupdf(x_vector| x_vector, inverse(x_cov));
    target += neg_binomial_2_lpmf(y_arr| exp(theta + x_matrix * x_vector), phi);
    target += neg_binomial_2_lpmf(y_arr| exp(x_matrix * x_vector + theta), phi);
    target += neg_binomial_2_lpmf(y_arr| exp(x_matrix * x_vector), phi);
    target += neg_binomial_2_lupmf(y_arr| exp(theta + x_matrix * x_vector), phi);
    target += neg_binomial_2_lupmf(y_arr| exp(x_matrix * x_vector + theta), phi);
    target += neg_binomial_2_lupmf(y_arr| exp(x_matrix * x_vector), phi);
    target += neg_binomial_2_log_lpmf(y_arr| (theta + x_matrix * x_vector), phi);
    target += neg_binomial_2_log_lpmf(y_arr| (x_matrix * x_vector + theta), phi);
    target += neg_binomial_2_log_lpmf(y_arr| (x_matrix * x_vector), phi);
    target += neg_binomial_2_log_lupmf(y_arr| (theta + x_matrix * x_vector), phi);
    target += neg_binomial_2_log_lupmf(y_arr| (x_matrix * x_vector + theta), phi);
    target += neg_binomial_2_log_lupmf(y_arr| (x_matrix * x_vector), phi);
    target += neg_binomial_2_lpmf(y_arr| exp(theta), phi);
    target += neg_binomial_2_lupmf(y_arr| exp(theta), phi);
    target += normal_lpdf(y_vector| theta + x_matrix * x_vector, phi);
    target += normal_lpdf(y_vector| x_matrix * x_vector + theta, phi);
    target += normal_lpdf(y_vector| x_matrix * x_vector, phi);
    target += normal_lupdf(y_vector| theta + x_matrix * x_vector, phi);
    target += normal_lupdf(y_vector| x_matrix * x_vector + theta, phi);
    target += normal_lupdf(y_vector| x_matrix * x_vector, phi);
    target += poisson_lpmf(y_arr| exp(theta + x_matrix * x_vector));
    target += poisson_lpmf(y_arr| exp(x_matrix * x_vector + theta));
    target += poisson_lpmf(y_arr| exp(x_matrix * x_vector));
    target += poisson_lupmf(y_arr| exp(theta + x_matrix * x_vector));
    target += poisson_lupmf(y_arr| exp(x_matrix * x_vector + theta));
    target += poisson_lupmf(y_arr| exp(x_matrix * x_vector));
    target += poisson_log_lpmf(y_arr| (theta + x_matrix * x_vector));
    target += poisson_log_lpmf(y_arr| (x_matrix * x_vector + theta));
    target += poisson_log_lpmf(y_arr| (x_matrix * x_vector));
    target += poisson_log_lupmf(y_arr| (theta + x_matrix * x_vector));
    target += poisson_log_lupmf(y_arr| (x_matrix * x_vector + theta));
    target += poisson_log_lupmf(y_arr| (x_matrix * x_vector));
    target += poisson_lpmf(y_arr| exp(x_vector));
    target += poisson_lupmf(y_arr| exp(x_vector));
    target += pow(2, theta);
    target += pow(theta, 2);
    target += pow(theta, 0.5);
    target += pow(theta, 1./2.);
    target += pow(theta, 1/2.);
    target += pow(theta, 1./2);
    target += pow(theta, 1/2);
    target += square(sd(x_vector));
    target += sqrt(2);
    target += sum(square(x_vector - y_vector));
    target += sum(diagonal(x_matrix));
    target += trace(x_matrix * transpose(y_matrix) * z_matrix * y_matrix);
    target += trace(quad_form(y_matrix, z_matrix));
    target += 1 - erf(x_vector);
    target += 1. - erf(x_vector);
    target += 1 - erfc(x_vector);
    target += 1. - erfc(x_vector);
    target += exp(x_vector) - 1;
    target += exp(x_vector) - 1.;
    target += 1 - gamma_p(theta, phi);
    target += 1. - gamma_p(theta, phi);
    target += 1 - gamma_q(theta, phi);
    target += 1. - gamma_q(theta, phi);
    target += matrix_exp(theta * x_matrix) * y_matrix;
    target += matrix_exp(x_matrix * theta) * y_matrix;
    target += matrix_exp(x_matrix) * y_matrix;
    target += phi * log(theta);
    target += log(theta) * phi;
    target += diag_matrix(x_vector) * x_cov * diag_matrix(x_vector);
    target += diag_matrix(x_vector) * (x_cov * diag_matrix(x_vector));
    target += transpose(x_vector) * x_cov * x_vector;
    target += transpose(x_vector) * (x_cov * x_vector);
    target += diag_matrix(x_vector) * x_cov;
    target += x_cov * diag_matrix(x_vector);
    target += 0 ? x_vector : y_vector;
    target += 7 ? x_vector : y_vector;
    }
      |}
  in
  let mir = constant_propagation mir in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        matrix[3, 2] x_matrix;
        matrix[2, 4] y_matrix;
        matrix[4, 2] z_matrix;
        vector[2] x_vector;
        vector[3] y_vector;
        matrix[2, 2] x_cov;
        real theta_u;
        real phi_u;
        {
          real theta;
          theta = 34.;
          real phi;
          phi = 5.;
          real x;
          int i;
          i = 23;
          int j;
          j = 32;
          array[int, 3] y_arr;
          y_arr = FnMakeArray__(32, 2, 35);
          target += 23;
          target += -23;
          target += 0;
          target += 34.;
          target += -34.;
          target += 55;
          target += -9;
          target += 736;
          target += 0;
          target += 0;
          target += 1;
          target += 1;
          target += 1;
          target += 0;
          target += 0;
          target += 1;
          target += 1;
          target += 39.;
          target += 29.;
          target += 170.;
          target += 6.8;
          target += 0;
          target += 1;
          target += 0;
          target += 0;
          target += 1;
          target += 1;
          target += 1;
          target += 1;
          target += bernoulli_logit_glm_lpmf(y_arr, x_matrix, 34., x_vector);
          target += bernoulli_logit_glm_lpmf(y_arr, x_matrix, 34., x_vector);
          target += bernoulli_logit_glm_lpmf(y_arr, x_matrix, 0, x_vector);
          target += bernoulli_logit_glm_lupmf(y_arr, x_matrix, 34., x_vector);
          target += bernoulli_logit_glm_lupmf(y_arr, x_matrix, 34., x_vector);
          target += bernoulli_logit_glm_lupmf(y_arr, x_matrix, 0, x_vector);
          target += bernoulli_logit_glm_lpmf(y_arr, x_matrix, 34., x_vector);
          target += bernoulli_logit_glm_lpmf(y_arr, x_matrix, 34., x_vector);
          target += bernoulli_logit_glm_lpmf(y_arr, x_matrix, 0, x_vector);
          target += bernoulli_logit_glm_lupmf(y_arr, x_matrix, 34., x_vector);
          target += bernoulli_logit_glm_lupmf(y_arr, x_matrix, 34., x_vector);
          target += bernoulli_logit_glm_lupmf(y_arr, x_matrix, 0, x_vector);
          target += bernoulli_logit_lpmf(y_arr, x_vector);
          target += bernoulli_logit_lupmf(y_arr, x_vector);
          target += binomial_logit_lpmf(y_arr, 32, x_vector);
          target += binomial_logit_lupmf(y_arr, 32, x_vector);
          target += categorical_logit_lpmf(y_arr, x_vector);
          target += categorical_logit_lupmf(y_arr, x_vector);
          target += columns_dot_self(x_matrix);
          target += dot_self(x_vector);
          target += inv_sqrt(x_vector);
          target += inv_square(x_vector);
          target += log1m_exp(x_vector);
          target += log1m_inv_logit(x_vector);
          target += log((promote(1, real, data) - x_matrix));
          target += log1m_exp(x_vector);
          target += log1m_inv_logit(x_vector);
          target += log((1. - x_matrix));
          target += log1p_exp(x_vector);
          target += log((promote(1, real, data) + x_matrix));
          target += log_determinant(x_matrix);
          target += log_diff_exp(34., 34.);
          target += log(falling_factorial(5., 23));
          target += log(rising_factorial(5., 23));
          target += log_inv_logit(34.);
          target += log_softmax(x_vector);
          target += log_sum_exp(x_vector);
          target += log_sum_exp(theta_u, phi_u);
          target += multi_normal_prec_lpdf(x_vector, x_vector, x_cov);
          target += multi_normal_prec_lupdf(x_vector, x_vector, x_cov);
          target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix, 34., x_vector, 5.);
          target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix, 34., x_vector, 5.);
          target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix, 0, x_vector, 5.);
          target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix, 34., x_vector, 5.);
          target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix, 34., x_vector, 5.);
          target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix, 0, x_vector, 5.);
          target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix, 34., x_vector, 5.);
          target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix, 34., x_vector, 5.);
          target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix, 0, x_vector, 5.);
          target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix, 34., x_vector, 5.);
          target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix, 34., x_vector, 5.);
          target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix, 0, x_vector, 5.);
          target += neg_binomial_2_log_lpmf(y_arr, 34., 5.);
          target += neg_binomial_2_log_lupmf(y_arr, 34., 5.);
          target += normal_id_glm_lpdf(y_vector, x_matrix, 34., x_vector, 5.);
          target += normal_id_glm_lpdf(y_vector, x_matrix, 34., x_vector, 5.);
          target += normal_id_glm_lpdf(y_vector, x_matrix, 0, x_vector, 5.);
          target += normal_id_glm_lupdf(y_vector, x_matrix, 34., x_vector, 5.);
          target += normal_id_glm_lupdf(y_vector, x_matrix, 34., x_vector, 5.);
          target += normal_id_glm_lupdf(y_vector, x_matrix, 0, x_vector, 5.);
          target += poisson_log_glm_lpmf(y_arr, x_matrix, 34., x_vector);
          target += poisson_log_glm_lpmf(y_arr, x_matrix, 34., x_vector);
          target += poisson_log_glm_lpmf(y_arr, x_matrix, 0, x_vector);
          target += poisson_log_glm_lupmf(y_arr, x_matrix, 34., x_vector);
          target += poisson_log_glm_lupmf(y_arr, x_matrix, 34., x_vector);
          target += poisson_log_glm_lupmf(y_arr, x_matrix, 0, x_vector);
          target += poisson_log_glm_lpmf(y_arr, x_matrix, 34., x_vector);
          target += poisson_log_glm_lpmf(y_arr, x_matrix, 34., x_vector);
          target += poisson_log_glm_lpmf(y_arr, x_matrix, 0, x_vector);
          target += poisson_log_glm_lupmf(y_arr, x_matrix, 34., x_vector);
          target += poisson_log_glm_lupmf(y_arr, x_matrix, 34., x_vector);
          target += poisson_log_glm_lupmf(y_arr, x_matrix, 0, x_vector);
          target += poisson_log_lpmf(y_arr, x_vector);
          target += poisson_log_lupmf(y_arr, x_vector);
          target += exp2(34.);
          target += square(34.);
          target += sqrt(34.);
          target += sqrt(34.);
          target += sqrt(34.);
          target += sqrt(34.);
          target += pow(34., 0);
          target += variance(x_vector);
          target += sqrt2();
          target += squared_distance(x_vector, y_vector);
          target += trace(x_matrix);
          target += trace_gen_quad_form(x_matrix, z_matrix, y_matrix);
          target += trace_quad_form(y_matrix, z_matrix);
          target += erfc(x_vector);
          target += erfc(x_vector);
          target += erf(x_vector);
          target += erf(x_vector);
          target += expm1(x_vector);
          target += expm1(x_vector);
          target += gamma_q(34., 5.);
          target += gamma_q(34., 5.);
          target += gamma_p(34., 5.);
          target += gamma_p(34., 5.);
          target += scale_matrix_exp_multiply(34., x_matrix, y_matrix);
          target += scale_matrix_exp_multiply(34., x_matrix, y_matrix);
          target += matrix_exp_multiply(x_matrix, y_matrix);
          target += lmultiply(5., 34.);
          target += lmultiply(5., 34.);
          target += quad_form_diag(x_cov, x_vector);
          target += quad_form_diag(x_cov, x_vector);
          target += quad_form(x_cov, x_vector);
          target += quad_form(x_cov, x_vector);
          target += diag_pre_multiply(x_vector, x_cov);
          target += diag_post_multiply(x_cov, x_vector);
          target += y_vector;
          target += x_vector;
        }
      }


      generate_quantities {
        data matrix[3, 2] x_matrix;
        data matrix[2, 4] y_matrix;
        data matrix[4, 2] z_matrix;
        data vector[2] x_vector;
        data vector[3] y_vector;
        data matrix[2, 2] x_cov;
        data real theta_u;
        data real phi_u;
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      }


      output_vars {
        parameters matrix[3, 2] x_matrix; //matrix[3, 2]
        parameters matrix[2, 4] y_matrix; //matrix[2, 4]
        parameters matrix[4, 2] z_matrix; //matrix[4, 2]
        parameters vector[2] x_vector; //vector[2]
        parameters vector[3] y_vector; //vector[3]
        parameters matrix[2, 2] x_cov; //vector[3]
        parameters real theta_u; //real
        parameters real phi_u; //real
      } |}]

let%expect_test "lazy code motion" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print({3.0});
        print({3.0});
        print({3.0});
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data array[] real lcm3__;
      {
        lcm3__ = FnMakeArray__(3.0);
        FnPrint__(lcm3__);
        FnPrint__(lcm3__);
        FnPrint__(lcm3__);
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 2" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        for (i in 1:2)
          print(3 + 4);
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        for(i in 1:2) {
          FnPrint__((3 + 4));
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 3" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print(3);
        print(3 + 5);
        print((3 + 5) + 7);
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm4__;
      data int lcm3__;
      {
        FnPrint__(3);
        lcm3__ = (3 + 5);
        FnPrint__(lcm3__);
        FnPrint__((lcm3__ + 7));
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 4" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int b;
        int c;
        int x;
        int y;
        b = 1;
        if (1) {
          ;
          ;
          ;
        } else {
          x = b + c;
          ;
        }
        y = b + c;
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  (* TODO: make sure that these temporaries do not get assigned level DataOnly
     unless appropriate *)
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        int b;
        int c;
        int x;
        int y;
        b = 1;
        if(1) {
          {
            ;
            ;
            ;
          }
          lcm3__ = (b + c);
          ;
        } else {
          {
            lcm3__ = (b + c);
            x = lcm3__;
            ;
          }
          ;
        }
        y = lcm3__;
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 5" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int b;
        int c;
        int x;
        int y;
        b = 1;
        if (1) {
          ;
          ;
          ;
        } else {
          if (2) x = b + c;
          ;
        }
        y = b + c;
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        int b;
        int c;
        int x;
        int y;
        b = 1;
        if(1) {
          {
            ;
            ;
            ;
          }
          lcm3__ = (b + c);
          ;
        } else {
          {
            if(2) {
              lcm3__ = (b + c);
              x = lcm3__;
              ;
            } else lcm3__ = (b + c);
                   ;
            ;
          }
          ;
        }
        y = lcm3__;
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 6" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x;
        int y;
        if (2)
          x = 1 + 2;
        y = 4 + 3;
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm4__;
      data int lcm3__;
      {
        int x;
        int y;
        if(2) x = (1 + 2);
        y = (4 + 3);
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 7" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int a;
        int b;
        int c;
        int x;
        int y;
        int z;
        if (1) {
          a = c;
          x = a + b;
        } else ;
        if (2) {
          if (3) {
            ;
            while (4) y = a + b;
            ;
          } else {
              ;
              while (5) ;
              y = a + b;
            }
            z = a + b;
          } else ;
          ;
        }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        int a;
        int b;
        int c;
        int x;
        int y;
        int z;
        if(1) {
          a = c;
          x = (a + b);
        } else ;
        if(2) {
          if(3) {
            lcm3__ = (a + b);
            ;
            while(4) y = lcm3__;
            ;
          } else {
            ;
            while(5) ;
            lcm3__ = (a + b);
            y = lcm3__;
          }
          z = lcm3__;
        } else ;
        ;
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 8, _lp functions not optimized" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int foo_lp(int x) { target += 1; return 24; }
        int foo(int x) { return 24; }
      }
      model {
        print(foo(foo_lp(1)));
        print(foo(foo_lp(1)));
        print(foo(foo(1)));
        print(foo(foo(1)));
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int foo_lp(int x) {
        {
          target += 1;
          return 24;
        }
      }
      int foo(int x) {
        {
          return 24;
        }
      }
    }



    log_prob {
      data int lcm3__;
      {
        FnPrint__(foo(foo_lp(1)));
        FnPrint__(foo(foo_lp(1)));
        lcm3__ = foo(foo(1));
        FnPrint__(lcm3__);
        FnPrint__(lcm3__);
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 9" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x;
        while (x * 2) print("hello") ;
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        int x;
        while((x * 2)) FnPrint__("hello");
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 10" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x;
        x = 3;
        print(x * 2);
        x = 2;
        print(x * 2);
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        int x;
        x = 3;
        FnPrint__((x * 2));
        x = 2;
        FnPrint__((x * 2));
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 11" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        {
          int x;
          print(x * 2);
        }
        {
          int x;
          print(x * 2);
        }
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        {
          int x;
          FnPrint__((x * 2));
        }
        {
          int x;
          FnPrint__((x * 2));
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 12" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x;
        for (i in 1:6) {
          print(x + 42);
          x = 3;
        }
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        int x;
        for(i in 1:6) {
          FnPrint__((x + 42));
          x = 3;
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 13" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        real temp;
        if (2 > 3)
          temp = 2 * 2;
        else
          print("hello");
        temp =  2 * 2;
        real temp2;
        for (i in 2 : 3) {
            temp2 = 2 * 3;
            target += temp;
            target += temp2;
        }
      }
      |}
  in
  let mir = one_step_loop_unrolling mir in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      real lcm7__;
      real lcm6__;
      data int lcm5__;
      data int lcm4__;
      data int lcm3__;
      {
        real temp;
        if((2 > 3)) {
          lcm6__ = promote((2 * 2), real, var);
          temp = lcm6__;
          ;
        } else {
          FnPrint__("hello");
          lcm6__ = promote((2 * 2), real, var);
          ;
        }
        temp = lcm6__;
        real temp2;
        if((3 >= 2)) {
          lcm7__ = promote((2 * 3), real, var);
          temp2 = lcm7__;
          target += temp;
          lcm3__ = (2 + 1);
          target += temp2;
          for(i in lcm3__:3) {
            temp2 = lcm7__;
            target += temp;
            target += temp2;
          }
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion name reuse" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        {
          array[2, 3] int vs;
          for (v in vs) {
          }
        }

        {
          matrix[2, 3] vs;
          for (v in vs) {
          }
        }
      } |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  let mir = block_fixing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data array[] int lcm7__;
      real lcm6__;
      int lcm5__;
      data int lcm4__;
      int lcm3__;
      {
        {
          array[array[int, 3], 2] vs;
          for(idx1__ in 1:FnLength__(vs)) {
            {
              data array[] int v;
              v = vs[idx1__];
            }
          }
        }
        {
          matrix[2, 3] vs;
          for(idx1__ in 1:rows(vs)) {
            lcm5__ = FnLength__(vs[idx1__]);
            {
              for(idx2__ in 1:lcm5__) {
                {
                  real v;
                  v = vs[idx1__, idx2__];
                }
              }
            }
          }
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test
    "cool example: expression propagation + partial evaluation + lazy code \
     motion + dead code elimination" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        real x;
        int y;
        real theta;
        for (i in 1:100000) {
          theta = inv_logit(x);
          target += bernoulli_lpmf(y| theta);
        }
      }
      |}
  in
  let mir = expression_propagation mir in
  let mir = partial_evaluation mir in
  let mir = one_step_loop_unrolling mir in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm6__;
      data int lcm5__;
      real lcm4__;
      real lcm3__;
      {
        real x;
        int y;
        real theta;
        if((100000 >= 1)) {
          lcm4__ = inv_logit(x);
          lcm3__ = bernoulli_logit_lpmf(y, x);
          lcm5__ = (1 + 1);
          target += lcm3__;
          for(i in lcm5__:100000) {
            target += lcm3__;
          }
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "block fixing" =
  let mir = reset_and_mir_of_string {|
      model {
      }
      |} in
  let mir =
    { mir with
      Middle.Program.log_prob=
        [ Stmt.
            { pattern=
                IfElse
                  ( Expr.Helpers.zero
                  , { pattern=
                        While
                          ( Expr.Helpers.zero
                          , {pattern= SList []; meta= Location_span.empty} )
                    ; meta= Location_span.empty }
                  , None )
            ; meta= Location_span.empty } ] } in
  let mir = block_fixing mir in
  print_s [%sexp (mir : Program.Typed.t)];
  [%expect
    {|
      ((functions_block ()) (input_vars ()) (prepare_data ())
       (log_prob
        (((pattern
           (IfElse
            ((pattern (Lit Int 0))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (While
               ((pattern (Lit Int 0))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern (Block ())) (meta <opaque>))))
             (meta <opaque>))
            ()))
          (meta <opaque>))))
       (reverse_mode_log_prob ())
       (generate_quantities
        (((pattern
           (IfElse
            ((pattern
              (FunApp (Operator PNot)
               (((pattern
                  (EOr
                   ((pattern (Var emit_transformed_parameters__))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   ((pattern (Var emit_generated_quantities__))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Return ())) (meta <opaque>)) ()))
          (meta <opaque>))
         ((pattern
           (IfElse
            ((pattern
              (FunApp (Operator PNot)
               (((pattern (Var emit_generated_quantities__))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Return ())) (meta <opaque>)) ()))
          (meta <opaque>))))
       (transform_inits ()) (unconstrain_array ()) (output_vars ()) (prog_name "")
       (prog_path "")) |}]

let%expect_test "one-step loop unrolling" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        int x;
        for (i in x:6) print("hello");
        while (1<2) print("goodbye");
        for (i in 1:1) for (j in 2:2) print("nested");
      }
      |}
  in
  let mir = one_step_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      prepare_data {
        data int x;
        if((6 >= x)) {
          FnPrint__("hello");
          for(i in (x + 1):6) {
            FnPrint__("hello");
          }
        }
        if((1 < 2)) {
          FnPrint__("goodbye");
          while((1 < 2)) FnPrint__("goodbye");
        }
        if((1 >= 1)) {
          if((2 >= 2)) {
            FnPrint__("nested");
            for(j in (2 + 1):2) {
              FnPrint__("nested");
            }
          }
          for(i in (1 + 1):1) {
            if((2 >= 2)) {
              FnPrint__("nested");
              for(j in (2 + 1):2) {
                FnPrint__("nested");
              }
            }
          }
        }
      }



      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "adlevel_optimization" =
  let mir =
    reset_and_mir_of_string
      {|
      parameters {
        real w;
      }
      transformed parameters {
        {
          int x;
          real y;
          real z;
          real z_data;
          if (1 > 2)
            y = y + x;
          else
            y = y + w;
          if (2 > 1)
            z = y;
          if (3 > 1)
            z_data = x;
          print(z);
          print(z_data);
        }
      }
      |}
  in
  let mir = optimize_ad_levels mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        real w;
        {
          data int x;
          real y;
          real z;
          data real z_data;
          if((1 > 2)) y = (y + promote(x, real, data)); else y = (y + w);
          if((2 > 1)) z = y;
          if((3 > 1)) z_data = promote(x, real, data);
          FnPrint__(z);
          FnPrint__(z_data);
        }
      }


      generate_quantities {
        data real w;
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        {
          data int x;
          data real y;
          data real z;
          data real z_data;
          if((1 > 2)) y = (y + promote(x, real, data)); else y = (y + w);
          if((2 > 1)) z = y;
          if((3 > 1)) z_data = promote(x, real, data);
          FnPrint__(z);
          FnPrint__(z_data);
        }
        if(!(emit_generated_quantities__)) return;
      }


      output_vars {
        parameters real w; //real
      } |}]

let%expect_test "adlevel_optimization expressions" =
  let mir =
    reset_and_mir_of_string
      {|
      parameters {
        real w;
      }
      transformed parameters {
        {
          int x;
          real y;
          real z;
          real z_data;
          if (1 > 2)
            y = y + x;
          else
            y = y + w;
          if (2 > 1)
            z = y;
          if (3 > 1)
            z_data = x;
          print(z);
          print(z_data);
        }
      }
      |}
  in
  let mir = optimize_ad_levels mir in
  print_s [%sexp (mir.log_prob : Stmt.Located.t list)];
  [%expect
    {|
    (((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id w) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Block
        (((pattern
           (Decl (decl_adtype DataOnly) (decl_id x) (decl_type (Sized SInt))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id y) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id z) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype DataOnly) (decl_id z_data)
            (decl_type (Sized SReal)) (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (IfElse
            ((pattern
              (FunApp (Operator Greater)
               (((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 2))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Assignment ((LVariable y) ()) UReal
               ((pattern
                 (FunApp (Operator Plus)
                  (((pattern (Var y))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (Promotion
                      ((pattern (Var x))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      UReal DataOnly))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            (((pattern
               (Assignment ((LVariable y) ()) UReal
                ((pattern
                  (FunApp (Operator Plus)
                   (((pattern (Var y))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                    ((pattern (Var w))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (IfElse
            ((pattern
              (FunApp (Operator Greater)
               (((pattern (Lit Int 2))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Assignment ((LVariable z) ()) UReal
               ((pattern (Var y))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ()))
          (meta <opaque>))
         ((pattern
           (IfElse
            ((pattern
              (FunApp (Operator Greater)
               (((pattern (Lit Int 3))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Assignment ((LVariable z_data) ()) UReal
               ((pattern
                 (Promotion
                  ((pattern (Var x))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  UReal DataOnly))
                (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
             (meta <opaque>))
            ()))
          (meta <opaque>))
         ((pattern
           (NRFunApp (CompilerInternal FnPrint)
            (((pattern (Var z))
              (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
          (meta <opaque>))
         ((pattern
           (NRFunApp (CompilerInternal FnPrint)
            (((pattern (Var z_data))
              (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
          (meta <opaque>)))))
      (meta <opaque>)))
    |}]

let%expect_test "adlevel_optimization 2" =
  let mir =
    reset_and_mir_of_string
      {|
      parameters {
        real w;
      }
      transformed parameters {
        real w_trans = 1;
        {
          int x;
          array[2] real y;
          real z;
          real z_data;
          if (1 > 2)
            y[1] = y[1] + x;
          else
            y[2] = y[2] + w;
          if (2 > 1)
            z = y[1];
          if (3 > 1)
            z_data = x;
          print(z);
          print(z_data);
        }
      }
      |}
  in
  let mir = optimize_ad_levels mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        real w;
        data real w_trans;
        w_trans = promote(1, real, data);
        {
          data int x;
          array[real, 2] y;
          real z;
          data real z_data;
          if((1 > 2)) y[1] = (y[1] + promote(x, real, data)); else y[2] = (y[2] + w);
          if((2 > 1)) z = y[1];
          if((3 > 1)) z_data = promote(x, real, data);
          FnPrint__(z);
          FnPrint__(z_data);
        }
      }


      generate_quantities {
        data real w;
        data real w_trans;
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        w_trans = promote(1, real, data);
        {
          data int x;
          data array[real, 2] y;
          data real z;
          data real z_data;
          if((1 > 2)) y[1] = (y[1] + promote(x, real, data)); else y[2] = (y[2] + w);
          if((2 > 1)) z = y[1];
          if((3 > 1)) z_data = promote(x, real, data);
          FnPrint__(z);
          FnPrint__(z_data);
        }
        if(!(emit_generated_quantities__)) return;
      }


      output_vars {
        parameters real w; //real
        transformed_parameters real w_trans; //real
      } |}]

let%expect_test "Mapping acts recursively" =
  let from = Expr.Helpers.variable "x" in
  let into = Expr.Helpers.variable "y" in
  let unpattern p = {Stmt.pattern= p; meta= Location_span.empty} in
  let s =
    Stmt.Pattern.NRFunApp
      ( CompilerInternal (FnWriteParam {var= from; unconstrain_opt= None})
      , [from] ) in
  let m = ExprMap.of_list [(from, into)] in
  let s' = expr_subst_stmt_base m s in
  Fmt.str "@[<v>%a@]" Stmt.Located.pp (unpattern s') |> print_endline;
  [%expect {| (FnWriteParam(unconstrain_opt())(var y))__(y); |}]

(* ---- partial evaluation: known sizes of vectorized slices ---- *)

let print_vectorized_then_partial_eval s =
  let mir = vectorize_loops (reset_and_mir_of_string s) |> partial_evaluation in
  List.iter mir.functions_block ~f:(fun fd ->
      Fmt.str "@[<v>%a@]" (Program.pp_fun_def Stmt.Located.pp) fd
      |> print_endline);
  Fmt.str "@[<v>%a@]" (Fmt.list ~sep:Fmt.cut Stmt.Located.pp) mir.log_prob
  |> print_endline

let%expect_test "partial evaluation: transformed data sizes are trusted" =
  (* Declared sizes never change at runtime, so a transformed data vector
     spanning the range appears bare. *)
  print_vectorized_then_partial_eval
    {|
      data {
        int<lower=0> N;
      }
      transformed data {
        vector[N] w;
        w = rep_vector(1.5, N);
      }
      parameters {
        real mu;
        real<lower=0> sigma;
      }
      model {
        for (n in 1 : N) {
          target += normal_lpdf(w[n] | mu, sigma);
        }
      }
      |};
  [%expect
    {|
    real mu;
    real sigma;
    {
      if((N >= 1)) {
        target += normal_lpdf(w, mu, sigma);
      }
    }
    |}]

let%expect_test
    "partial evaluation: generated quantity names are not trusted sizes" =
  (* A generated quantity is not in scope in the model block, so a model local
     may reuse its name at another size. The local x has three elements and the
     loop covers two, so the slice form is required. *)
  print_vectorized_then_partial_eval
    {|
      model {
        vector[3] x = rep_vector(1.0, 3);
        for (i in 1 : 2) {
          x[i] ~ std_normal();
        }
      }
      generated quantities {
        vector[2] x;
      }
      |};
  [%expect
    {|
    {
      vector[3] x;
      x = rep_vector(1.0, 3);
      if(1) {
        target += std_normal_lupdf(x[1:2]);
      }
    }
    |}]

let%expect_test
    "partial evaluation: reassigned size keeps the required rhs slice" =
  print_vectorized_then_partial_eval
    {|
      data {
        int<lower=1> N;
        vector[N] x;
      }
      model {
        int M = N;
        vector[M] y = x;
        M = N - 1;
        vector[M] z;
        for (i in 1 : M) {
          z[i] = y[i];
        }
        print(z);
      }
      |};
  [%expect
    {|
    {
      int M;
      M = N;
      FnValidateSize__("y", "M", M);
      vector[M] y;
      y = x;
      M = (N - 1);
      FnValidateSize__("z", "M", M);
      vector[M] z;
      if((M >= 1)) {
        z[:] = y[1:M];
      }
      FnPrint__(z);
    }
    |}]

let%expect_test "inlined data actuals keep their adlevel" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void prior_lp(real v, real p1, real p2) {
          v ~ normal(p1, p2);
          target += normal_lcdf(1 | p1, p2);
        }
        void priors_lp(vector v, vector p) {
          for (i in 1:2) prior_lp(v[i], p[2 * i - 1], p[2 * i]);
          if (v[1] > 0) v[2] ~ normal(0, p[4]);
        }
      }
      data {
        vector[4] p;
      }
      parameters {
        vector[2] v;
      }
      model {
        priors_lp(v, p);
      }
      |}
  in
  let mir = function_inlining mir in
  let rec densities acc (s : Stmt.Located.t) =
    let acc =
      match s.pattern with
      | TargetPE {pattern= FunApp (StanLib (name, _), args); _} ->
          (name, List.map ~f:Expr.Typed.adlevel_of args) :: acc
      | Decl {decl_id; decl_adtype; _} -> (decl_id, [decl_adtype]) :: acc
      | _ -> acc in
    Stmt.Pattern.fold (fun acc _ -> acc) densities acc s.pattern in
  List.fold_left ~init:[] ~f:densities mir.log_prob
  |> List.rev
  |> List.iter ~f:(fun (name, ads) ->
      print_s [%sexp (name : string), (ads : UnsizedType.autodifftype list)]);
  [%expect
    {|
    (v (AutoDiffable))
    (inline_prior_lp_p2_arg4__ (DataOnly))
    (inline_prior_lp_p1_arg3__ (DataOnly))
    (inline_prior_lp_v_arg2__ (AutoDiffable))
    (normal_lpdf (AutoDiffable DataOnly DataOnly))
    (normal_lcdf (DataOnly DataOnly DataOnly))
    (normal_lpdf (AutoDiffable DataOnly DataOnly))
    |}]

let%expect_test "inlined calls with data actuals return data" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real widen(real s) {
          return 2 * s;
        }
        void shifted_lp(real y, real s) {
          real wide = 2 * s;
          y ~ normal(1, wide);
        }
        real pick(real x, real s) {
          real wide = s;
          return x > 0 ? x : 1.0;
        }
      }
      data {
        real s;
      }
      parameters {
        real tau;
      }
      model {
        tau ~ normal(0, widen(s));
        shifted_lp(0.25, s);
        shifted_lp(tau, s);
        tau ~ normal(pick(s, s), pick(tau, s));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real tau;
    {
      data real inline_widen_return1__;
      {
        inline_widen_return1__ = (promote(2, real, data) * s);
      }
      target += normal_lupdf(tau, promote(0, real, data), inline_widen_return1__);
      {
        data real inline_shifted_lp_wide3__;
        inline_shifted_lp_wide3__ = (promote(2, real, data) * s);
        target += normal_lupdf(0.25, promote(1, real, data),
                               inline_shifted_lp_wide3__);
      }
      {
        real inline_shifted_lp_wide5__;
        inline_shifted_lp_wide5__ = (promote(2, real, data) * s);
        target += normal_lupdf(tau, promote(1, real, data),
                               inline_shifted_lp_wide5__);
      }
      real inline_pick_return10__;
      data real inline_pick_return7__;
      {
        real inline_pick_wide11__;
        inline_pick_wide11__ = s;
        inline_pick_return10__ = ((tau > 0) ? tau : promote(1.0, real, var));
      }
      {
        data real inline_pick_wide8__;
        inline_pick_wide8__ = s;
        inline_pick_return7__ = ((s > 0) ? s : promote(1.0, real, data));
      }
      target += normal_lupdf(tau, inline_pick_return7__, inline_pick_return10__);
    }
    |}]

let%expect_test "demoted inlined containers stay arrays of structs" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        vector indices(int M, real L) {
          return linspaced_vector(M, 1, M) / L;
        }
      }
      data {
        int M;
        real L;
      }
      parameters {
        real rho;
      }
      model {
        vector[M] d = rho * indices(M, L);
        d ~ normal(0, 1);
      }
      |}
  in
  let mir = {mir with reverse_mode_log_prob= mir.log_prob} in
  let mir = optimization_suite ~settings:(level_optimizations O1) mir in
  let rec decls acc (s : Stmt.Located.t) =
    let acc =
      match s.pattern with
      | Decl {decl_id; decl_adtype; decl_type= Sized st; _} ->
          (decl_id, decl_adtype, SizedType.get_mem_pattern st) :: acc
      | _ -> acc in
    Stmt.Pattern.fold (fun acc _ -> acc) decls acc s.pattern in
  List.fold_left ~init:[] ~f:decls mir.reverse_mode_log_prob
  |> List.rev
  |> List.iter ~f:(fun (name, ad, mem) ->
      print_s
        [%sexp
          (name : string)
        , (ad : UnsizedType.autodifftype)
        , (mem : Mem_pattern.t)]);
  [%expect
    {|
    (rho AutoDiffable AoS)
    (d AutoDiffable AoS)
    (inline_indices_return1__ DataOnly AoS)
    |}]

let%expect_test "inlined arguments are evaluated where the call is" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real g(real x) {
          return x * 3;
        }
        real f(real x) {
          return x + x;
        }
      }
      data {
        int n;
        vector[n] v;
      }
      parameters {
        real y;
      }
      model {
        real x = 1;
        target += f(g(y) + 1);
        target += n > 0 ? f(v[n] * y) : 0;
        while (f(x * y) < 10) {
          x = x + 1;
        }
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real y;
    {
      real x;
      x = promote(1, real, var);
      real inline_g_return2__;
      real inline_f_x_arg4__;
      real inline_f_return1__;
      {
        inline_g_return2__ = (y * promote(3, real, data));
      }
      inline_f_x_arg4__ = (inline_g_return2__ + promote(1, real, data));
      {
        inline_f_return1__ = (inline_f_x_arg4__ + inline_f_x_arg4__);
      }
      target += inline_f_return1__;
      data int inline_condition_value9__;
      real inline_f_x_arg7__;
      real inline_f_return6__;
      inline_condition_value9__ = (n > 0);
      if(inline_condition_value9__) {
        inline_f_x_arg7__ = (v[n] * y);
        {
          inline_f_return6__ = (inline_f_x_arg7__ + inline_f_x_arg7__);
        }
      } else {

      }
      target += (inline_condition_value9__ ? inline_f_return6__ :
                 promote(0, real, var));
      real inline_f_x_arg11__;
      real inline_f_return10__;
      while(1) {
        inline_f_x_arg11__ = (x * y);
        {
          inline_f_return10__ = (inline_f_x_arg11__ + inline_f_x_arg11__);
        }
        if((inline_f_return10__ < 10)) ; else break;
        {
          x = (x + promote(1, real, data));
        }
      }
    }
    |}]

let%expect_test "an inlined tuple argument is evaluated once" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real first(tuple(real, real) t) {
          return t.1 + t.2;
        }
        tuple(real, real) pair(real x) {
          print("pair");
          return (x, x);
        }
        tuple(real, real) pair(vector x) {
          return (x[1], x[1]);
        }
      }
      parameters {
        real y;
      }
      model {
        target += first(pair(y));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real y;
    {
      tuple_ad(var, var)tuple(real, real) inline_first_t_arg2__;
      real inline_first_return1__;
      inline_first_t_arg2__ = pair(y);
      {
        inline_first_return1__ = (inline_first_t_arg2__.1 + inline_first_t_arg2__.2);
      }
      target += inline_first_return1__;
    }
    |}]

let%expect_test "partial evaluation does not trust an inlined argument's size" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real head_sum(vector y, int k) {
          return sum(y[1:k]);
        }
      }
      data {
        int N;
        vector[N] v;
      }
      parameters {
        real mu;
      }
      model {
        target += mu * head_sum(v + 1, 0);
      }
      |}
  in
  let mir = function_inlining mir |> partial_evaluation in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real mu;
    {
      data vector[0] inline_head_sum_y_arg2__;
      data real inline_head_sum_return1__;
      inline_head_sum_y_arg2__ = (v + promote(1, real, data));
      {
        inline_head_sum_return1__ = sum(inline_head_sum_y_arg2__[1:0]);
      }
      target += (mu * inline_head_sum_return1__);
    }
    |}]

let%expect_test "inlined operators on data actuals are data" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real gate(real y, real p) {
          if (y >= 0 && y <= 1) return p;
          return 0;
        }
      }
      data {
        real y;
      }
      parameters {
        real<lower=0, upper=1> p;
      }
      model {
        target += gate(y, p);
      }
      |}
  in
  let mir = function_inlining mir in
  let rec conds acc (s : Stmt.Located.t) =
    let acc =
      match s.pattern with
      | IfElse (c, _, _) -> Expr.Typed.adlevel_of c :: acc
      | _ -> acc in
    Stmt.Pattern.fold (fun acc _ -> acc) conds acc s.pattern in
  List.fold_left ~init:[] ~f:conds mir.log_prob
  |> List.rev
  |> List.iter ~f:(fun ad ->
      print_endline (if UnsizedType.has_autodiff ad then "autodiff" else "data"));
  [%expect {| data |}]

let%expect_test "inlined calls with only data actuals are data" =
  reset_and_mir_with_passes ["inlining"]
    {|
      functions {
        real widen(real s) { real t = 2 * s; return t; }
        void prior_lp(real x, real s) {
          real sd = 2 * s;
          x ~ normal(widen(s), sd);
          x ~ normal(widen(2 * s), widen(sd));
        }
      }
      data { real s; }
      parameters { real tau; }
      model {
        tau ~ normal(0, widen(s));
        prior_lp(tau, s);
        tau ~ normal(0, widen(tau));
      }
      |}
  |> print_log_prob;
  [%expect
    {|
    real tau = (FnReadParam(constrain Identity)(dims())(mem_pattern AoS))__();
    {
      data real inline_widen_return19__;
      {
        data real inline_widen_t20__;
        inline_widen_t20__ = (promote(2, real, data) * s);
        inline_widen_return19__ = inline_widen_t20__;
      }
      target += normal_lupdf(tau, promote(0, real, data), inline_widen_return19__);
      {
        real inline_prior_lp_sd22__;
        inline_prior_lp_sd22__ = (promote(2, real, data) * s);
        data real inline_widen_return23__;
        {
          data real inline_widen_t24__;
          inline_widen_t24__ = (promote(2, real, data) * s);
          inline_widen_return23__ = inline_widen_t24__;
        }
        target += normal_lupdf(tau, inline_widen_return23__,
                               inline_prior_lp_sd22__);
        real inline_widen_return30__;
        data real inline_widen_s_arg27__;
        data real inline_widen_return26__;
        {
          real inline_widen_t31__;
          inline_widen_t31__ = (promote(2, real, data) * inline_prior_lp_sd22__);
          inline_widen_return30__ = inline_widen_t31__;
        }
        inline_widen_s_arg27__ = (promote(2, real, data) * s);
        {
          data real inline_widen_t28__;
          inline_widen_t28__ = (promote(2, real, data) * inline_widen_s_arg27__);
          inline_widen_return26__ = inline_widen_t28__;
        }
        target += normal_lupdf(tau, inline_widen_return26__,
                               inline_widen_return30__);
      }
      real inline_widen_return34__;
      {
        real inline_widen_t35__;
        inline_widen_t35__ = (promote(2, real, data) * tau);
        inline_widen_return34__ = inline_widen_t35__;
      }
      target += normal_lupdf(tau, promote(0, real, data), inline_widen_return34__);
    }
    |}]

let%expect_test "dead code elimination keeps an unused draw" =
  let mir =
    reset_and_mir_of_string
      {|
      generated quantities {
        real b;
        {
          real a = normal_rng(0, 1);
          b = normal_rng(10, 1);
        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.generate_quantities
  |> print_endline;
  [%expect
    {|
    if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
    if(!(emit_generated_quantities__)) return;
    data real b;
    {
      data real a;
      a = normal_rng(0, 1);
      b = normal_rng(10, 1);
    }
    |}]

let%expect_test "dead code elimination keeps size and index checks" =
  let mir =
    reset_and_mir_of_string
      {|
      parameters {
        real x;
      }
      model {
        matrix[2, 3] z = [[1, 2, 3, 4], [4, 5, 6, 8]];
        array[2] real a;
        a[3] = 1;
        vector[0] v;
        v = rep_vector(1, 3);
        v = rep_vector(1, 4);
        real b = 1;
        x ~ normal(0, 5);
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real x;
    {
      matrix[2, 3] z;
      z = FnMakeRowVec__(FnMakeRowVec__(promote(1, real, data),
                                        promote(2, real, data),
                                        promote(3, real, data),
                                        promote(4, real, data)),
                         FnMakeRowVec__(promote(4, real, data),
                                        promote(5, real, data),
                                        promote(6, real, data),
                                        promote(8, real, data)));
      array[real, 2] a;
      a[3] = promote(1, real, var);
      vector[0] v;
      v = rep_vector(promote(1, real, data), 3);
      v = rep_vector(promote(1, real, data), 4);
      real b;
      target += normal_lupdf(x, promote(0, real, data), promote(5, real, data));
    }
    |}]

let%expect_test "dead code elimination keeps calls that can throw" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real f(real y) {
          reject("f rejects");
          return y;
        }
        real g(real x, real xc, array[] real theta, array[] real x_r,
               array[] int x_i) {
          return x ^ 2;
        }
      }
      data {
        int n;
      }
      parameters {
        real x;
      }
      model {
        real a = integrate_1d(g, 0.2, x, {x}, {1.0}, {1}, 0.01);
        real b = f(x);
        int i = n %/% 0;
        real c = x * 2 + 1;
        x ~ normal(0, 5);
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real x;
    {
      real a;
      a = integrate_1d(g, 0.2, x, FnMakeArray__(x), FnMakeArray__(1.0),
                       FnMakeArray__(1), 0.01);
      real b;
      b = f(x);
      int i;
      i = (n %/% 0);
      real c;
      target += normal_lupdf(x, promote(0, real, data), promote(5, real, data));
    }
    |}]

let%expect_test "dead code elimination keeps an index that can be out of bounds"
    =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        array[1] real y;
        vector[1] v;
      }
      parameters {
        real x;
      }
      model {
        real dead = y[2];
        real dead_v = v[2];
        real dead_sum = y[1] + exp(x);
        x ~ normal(0, 5);
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real x;
    {
      real dead;
      dead = y[2];
      real dead_v;
      dead_v = v[2];
      real dead_sum;
      dead_sum = (y[1] + exp(x));
      target += normal_lupdf(x, promote(0, real, data), promote(5, real, data));
    }
    |}]

let%expect_test "O1 keeps an unread index that can be out of bounds" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        array[1] real y;
      }
      parameters {
        real x;
      }
      model {
        real dead = y[2];
        x ~ normal(0, 5);
      }
      |}
  in
  let mir = optimization_suite ~settings:(level_optimizations O1) mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real x;
    {
      real dead;
      dead = y[2];
      target += normal_lupdf(x, promote(0, real, data), promote(5, real, data));
    }
    |}]

let%expect_test "dead code elimination removes calls that cannot throw" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        vector[2] v;
        vector[3] w;
      }
      parameters {
        real x;
      }
      model {
        real a = exp(x) + square(x) * fmin(x, 1);
        vector[2] b = inv_logit(v);
        real c = log1p(x);
        real d = Phi(x);
        vector[2] e = fmin(v, w);
        x ~ normal(0, 5);
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    real x;
    {
      real a;
      vector[2] b;
      b = inv_logit(v);
      real c;
      c = log1p(x);
      real d;
      d = Phi(x);
      vector[2] e;
      e = fmin(v, w);
      target += normal_lupdf(x, promote(0, real, data), promote(5, real, data));
    }
    |}]

let%expect_test "inlining evaluates a condition with a draw once" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real f_rng() {
          return normal_rng(0, 1);
        }
        void g(real x) {
        }
      }
      generated quantities {
        if (0.5 > normal_rng(0, 1) || 1) {
          print("a");
        }
        real b = 0.5 > normal_rng(0, 1) && f_rng() > 0;
        g(normal_rng(0, 1) > 1 ? 1.0 : 2.0);
        real c = normal_rng(0, 1) > 1 ? f_rng() : 2.0;
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.generate_quantities
  |> print_endline;
  [%expect
    {|
    if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
    if(!(emit_generated_quantities__)) return;
    if((0.5 > normal_rng(0, 1)) || 1) {
      FnPrint__("a");
    }
    data real b;
    data int inline_condition_value3__;
    data real inline_f_rng_return1__;
    inline_condition_value3__ = (0.5 > normal_rng(0, 1));
    if(inline_condition_value3__) {
      {
        inline_f_rng_return1__ = promote(normal_rng(0, 1), real, var);
      }
    }
    b = promote(inline_condition_value3__ && (inline_f_rng_return1__ > 0), real,
                data);
    data real inline_g_x_arg4__;
    inline_g_x_arg4__ = ((normal_rng(0, 1) > 1) ? 1.0 : 2.0);
    {

    }
    data real c;
    data int inline_condition_value8__;
    data real inline_f_rng_return6__;
    inline_condition_value8__ = (normal_rng(0, 1) > 1);
    if(inline_condition_value8__) {
      {
        inline_f_rng_return6__ = promote(normal_rng(0, 1), real, var);
      }
    } else {

    }
    c = (inline_condition_value8__ ? inline_f_rng_return6__ : 2.0);
    |}]

(* ---- vectorize_loops ---- *)

let print_vectorized s =
  let mir = vectorize_loops (reset_and_mir_of_string s) in
  Fmt.str "@[<v>%a@]" (Fmt.list ~sep:Fmt.cut Stmt.Located.pp) mir.log_prob
  |> print_endline

let rec target_increments (s : Stmt.Located.t) =
  match s.pattern with
  | TargetPE e -> [e]
  | p ->
      Stmt.Pattern.fold
        (fun acc _ -> acc)
        (fun acc s -> acc @ target_increments s)
        [] p

let%expect_test "vectorize: a scaled density keeps its type and adlevel" =
  let mir =
    vectorize_loops
      (reset_and_mir_of_string
         {|
      data {
        int<lower=0> N;
      }
      parameters {
        real mu;
      }
      model {
        for (n in 1 : N) {
          target += normal_lpdf(0.5 | mu, 1);
        }
      }
      |})
  in
  List.concat_map mir.log_prob ~f:target_increments
  |> List.iter ~f:(fun (e : Expr.Typed.t) ->
      Fmt.pr "%a : %a %s@." Expr.Typed.pp e UnsizedType.pp e.meta.type_
        (match e.meta.adlevel with
        | AutoDiffable -> "autodiff"
        | DataOnly -> "data"
        | TupleAD _ -> "tuple"));
  [%expect
    {| ((N - (1 - 1)) * normal_lpdf(0.5, mu, promote(1, real, data))) : real autodiff |}]

let%expect_test "vectorize: nothing runs when the loop has no iterations" =
  print_vectorized
    {|
      data {
        int<lower=0> N;
        vector[N] y;
      }
      parameters {
        real mu;
      }
      model {
        for (n in 3 : 1) {
          target += normal_lpdf(0.5 | mu, 1);
        }
        for (n in 1 : N) {
          target += normal_lpdf(y[n] | mu, 1);
        }
      }
      |};
  [%expect
    {|
    real mu;
    {
      if((1 >= 3)) {
        target += ((1 - (3 - 1)) * normal_lpdf(0.5, mu, promote(1, real, data)));
      }
      if((N >= 1)) {
        target += normal_lpdf(y[1:N], mu, promote(1, real, data));
      }
    }
    |}]

let%expect_test "vectorize: a user function is called once per iteration" =
  (* f prints, so calling it once instead of N times changes the output. *)
  print_vectorized
    {|
      functions {
        real f() {
          print("f");
          return 1;
        }
        real f(real x) {
          return x;
        }
      }
      data {
        int<lower=0> N;
        vector[N] y;
      }
      parameters {
        real mu;
      }
      model {
        for (n in 1 : N) {
          target += normal_lpdf(y[n] | mu, f());
        }
        for (n in 1 : N) {
          target += normal_lpdf(0.5 | mu, f());
        }
      }
      |};
  [%expect
    {|
    real mu;
    {
      for(n in 1:N) {
        target += normal_lpdf(y[n], mu, f());
      }
      for(n in 1:N) {
        target += normal_lpdf(0.5, mu, f());
      }
    }
    |}]

let%expect_test "vectorize: a user function in a loop bound is called once" =
  print_vectorized
    {|
      functions {
        int g() {
          print("g");
          return 2;
        }
        int g(real x) {
          return 1;
        }
      }
      data {
        vector[3] y;
      }
      parameters {
        real mu;
      }
      model {
        for (n in 1 : g()) {
          target += normal_lpdf(y[n] | mu, 1);
        }
      }
      |};
  [%expect
    {|
    real mu;
    {
      for(n in 1:g()) {
        target += normal_lpdf(y[n], mu, promote(1, real, data));
      }
    }
    |}]

let print_decl_inits stmts =
  let rec go Stmt.{pattern; _} =
    match pattern with
    | Stmt.Pattern.Decl {decl_id; initialize; _} ->
        let init =
          match initialize with
          | Stmt.Pattern.Uninit -> "Uninit"
          | Unfilled -> "Unfilled"
          | Default -> "Default"
          | Assign _ -> "Assign" in
        print_endline (decl_id ^ ": " ^ init)
    | p -> Stmt.Pattern.fold (fun () _ -> ()) (fun () s -> go s) () p in
  List.iter ~f:go stmts

let%expect_test "allow uninitialized decls: tuple component assignment" =
  let mir =
    reset_and_mir_of_string
      {|
      parameters { real mu; }
      generated quantities {
        tuple(real, real) t;
        t.1 = mu;
        tuple(real, real) u;
        u = (mu, mu);
      }
      |}
  in
  let mir = allow_uninitialized_decls mir in
  print_decl_inits mir.generate_quantities;
  [%expect {|
    mu: Default
    t: Default
    u: Unfilled
    |}]

let print_rev_log_prob (mir : Program.Typed.t) =
  Fmt.str "@[<v>%a@]"
    Fmt.(list ~sep:cut Stmt.Located.pp)
    mir.reverse_mode_log_prob
  |> print_endline

let%expect_test "soa: rep_vector inside a tuple or array literal stays AoS" =
  reset_and_mir_with_passes ["soa"]
    {|
      data {
        real d;
      }
      parameters {
        real mu;
        array[2] vector[2] pav;
      }
      model {
        tuple(real, vector[2]) x = (d, rep_vector(mu, 2));
        target += dot_self(x.2);
        target += {rep_vector(mu, 2), pav[1]}[2][1];
      }
      |}
  |> print_rev_log_prob;
  [%expect
    {|
    real mu = (FnReadParam(constrain Identity)(dims())(mem_pattern SoA))__();
    array[vector[2], 2]
      pav = (FnReadParam(constrain Identity)(dims(2 2))(mem_pattern AoS))__(
      );
    {
      tuple_ad(var, var)tuple(real, vector[2]) x;
      x = FnMakeTuple__(d, rep_vector(mu, 2));
      target += dot_self(x.2);
      target += FnMakeArray__(rep_vector(mu, 2), pav[1])[2][1];
    }
    |}]

let%expect_test "soa: ternaries nested in another expression are inspected" =
  reset_and_mir_with_passes ["soa"]
    {|
      data {
        vector[2] dv;
        int c;
      }
      parameters {
        real mu;
        vector[2] v;
        vector[2] w;
        array[2] real pa;
      }
      model {
        target += c ? mu : dot_product(c ? v : dv, v);
        target += square((c ? to_array_1d(w) : pa)[2]);
      }
      |}
  |> print_rev_log_prob;
  [%expect
    {|
    real mu = (FnReadParam(constrain Identity)(dims())(mem_pattern SoA))__();
    vector[2]
      v = (FnReadParam(constrain Identity)(dims(2))(mem_pattern AoS))__();
    vector[2]
      w = (FnReadParam(constrain Identity)(dims(2))(mem_pattern AoS))__();
    array[real, 2]
      pa = (FnReadParam(constrain Identity)(dims(2))(mem_pattern SoA))__(
      );
    {
      target += (c ? mu : dot_product((c ? v : promote(dv, real, var)), v));
      target += square((c ? to_array_1d(w) : pa)[2]);
    }
    |}]

let%expect_test "soa: assignment from a matrix ternary is AoS" =
  reset_and_mir_with_passes ["soa"]
    {|
      functions {
        vector f(vector a, real b) { return a * b; }
        vector f(vector a) { return a; }
      }
      data {
        vector[2] dv;
        int c;
      }
      parameters {
        real mu;
        vector[2] v;
      }
      model {
        vector[2] x;
        x = c ? dv : f(dv, mu);
        vector[2] y;
        y = (c ? dv : rep_vector(mu, 2)) * 2;
        vector[2] z;
        z = v + (c ? dv : rep_vector(mu, 2));
        vector[2] w;
        w = c ? dv : dv;
        target += dot_self(x) + dot_self(y) + dot_self(z) + dot_self(w + v);
      }
      |}
  |> Fmt.str "%a" Analysis_and_optimization.Memory_patterns.pp_mem_patterns
  |> print_endline;
  [%expect
    {|
    vector[2] v: SoA
    vector[2] x: AoS
    vector[2] y: AoS
    vector[2] z: SoA
    vector[2] w: SoA
    |}]

let%expect_test "vectorize: a lower bound that the body writes keeps the loop" =
  print_vectorized
    {|
      data {
        array[4] int three;
        vector[4] w;
      }
      model {
        array[4] int k = {1, 1, 1, 1};
        vector[4] z = rep_vector(0, 4);
        for (i in k[1] : 4) {
          k[i] = three[i];
          z[i] = w[i];
        }
        for (i in 1 : 4) {
          for (j in k[i] : 4) {
            z[j] = w[j];
          }
          k[i] = three[i];
        }
        print(k, z);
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
      for(i in 1:4) {
        if((4 >= k[i])) {
          z[k[i]:4] = w[k[i]:4];
        }
        k[i] = three[i];
      }
      FnPrint__(k, z);
    }
    |}]

let%expect_test "vectorize: a loop that can return keeps the loop" =
  let mir =
    vectorize_loops
      (reset_and_mir_of_string
         {|
      functions {
        real f_lp(vector y) {
          for (i in 1 : rows(y)) {
            if (y[i] < 0) {
              return 0;
            }
            target += normal_lpdf(y[i] | 0, 1);
          }
          for (i in 1 : rows(y)) {
            while (y[i] > 10) {
              return 2;
            }
            target += normal_lpdf(y[i] | 1, 1);
          }
          for (i in 1 : rows(y)) {
            for (j in 1 : 2) {
              if (y[j] > 5) {
                return 3;
              }
            }
            target += normal_lpdf(y[i] | 2, 1);
          }
          return 1;
        }
      }
      data {
        vector[3] y;
      }
      model {
        real r = f_lp(y);
      }
      |})
  in
  List.iter mir.functions_block ~f:(fun fd ->
      Fmt.str "@[<v>%a@]" (Program.pp_fun_def Stmt.Located.pp) fd
      |> print_endline);
  [%expect
    {|
    real f_lp(vector y) {
      {
        for(i in 1:rows(y)) {
          if((y[i] < 0)) {
            return promote(0, real, var);
          }
          target += normal_lpdf(y[i], promote(0, real, data),
                                promote(1, real, data));
        }
        for(i in 1:rows(y)) {
          while((y[i] > 10)) {
            return promote(2, real, var);
          }
          target += normal_lpdf(y[i], promote(1, real, data),
                                promote(1, real, data));
        }
        for(i in 1:rows(y)) {
          for(j in 1:2) {
            if((y[j] > 5)) {
              return promote(3, real, var);
            }
          }
          target += normal_lpdf(y[i], promote(2, real, data),
                                promote(1, real, data));
        }
        return promote(1, real, var);
      }
    }
    |}]

let%expect_test "vectorize: a variable declared in the loop body stays in it" =
  print_vectorized
    {|
      data {
        int<lower=0> N;
        vector[N] y;
      }
      model {
        vector[N] z;
        for (i in 1 : N) {
          real t;
          z[i] = y[i] + t;
        }
        for (i in 1 : N) {
          real s = y[i];
          z[i] = 2 * s;
        }
        for (i in 1 : N) {
          vector[N] u;
          u[i] = y[i];
        }
        print(z);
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
      for(i in 1:N) {
        real s;
        s = y[i];
        z[i] = (promote(2, real, data) * s);
      }
      for(i in 1:N) {
        FnValidateSize__("u", "N", N);
        vector[N] u;
        u[i] = y[i];
      }
      FnPrint__(z);
    }
    |}]
