open Std
open Middle

let trans_fn_kind kind name =
  let fname = Utils.stdlib_distribution_name name in
  match kind with
  | Ast.StanLib suffix -> Fun_kind.StanLib (fname, suffix)
  | UserDefined suffix -> UserDefined (fname, suffix)

let without_underscores s =
  String.split_on_char ~sep:'_' s |> String.concat ~sep:""

let drop_leading_zeros s =
  match String.find_first_index (fun c -> c <> '0') s with
  | Some p when p > 0 -> (
      match s.[p] with
      | 'e' | 'E' | '.' -> String.drop_first (p - 1) s
      | _ -> String.drop_first p s)
  | Some _ -> s
  | None -> "0"

let format_number s = s |> without_underscores |> drop_leading_zeros

let%expect_test "format_number0" =
  format_number "0_000." |> print_endline;
  [%expect "0."]

let%expect_test "format_number1" =
  format_number ".123_456" |> print_endline;
  [%expect ".123456"]

let rec op_to_funapp op args type_ =
  let loc = Ast.expr_loc_lub args in
  let adlevel =
    Ast.expr_ad_lub args |> Option.get
    (* correctness inherited from typechecking *) in
  Expr.
    { pattern= FunApp (Operator op, trans_exprs args)
    ; meta= Expr.Typed.Meta.create ~type_ ~adlevel ~loc () }

and trans_expr {Ast.expr; Ast.emeta} =
  let ewrap pattern =
    Expr.
      { pattern
      ; meta=
          Typed.Meta.
            {type_= emeta.Ast.type_; adlevel= emeta.ad_level; loc= emeta.loc} }
  in
  match expr with
  | Ast.Paren x -> trans_expr x
  | BinOp (lhs, And, rhs) -> EAnd (trans_expr lhs, trans_expr rhs) |> ewrap
  | BinOp (lhs, Or, rhs) -> EOr (trans_expr lhs, trans_expr rhs) |> ewrap
  | BinOp (lhs, op, rhs) -> op_to_funapp op [lhs; rhs] emeta.type_
  | PrefixOp (op, e) | Ast.PostfixOp (e, op) -> op_to_funapp op [e] emeta.type_
  | Ast.TernaryIf (cond, ifb, elseb) ->
      Expr.Pattern.TernaryIf (trans_expr cond, trans_expr ifb, trans_expr elseb)
      |> ewrap
  | Variable {name; _} -> Var name |> ewrap
  | IntNumeral x -> Lit (Int, format_number x) |> ewrap
  | RealNumeral x -> Lit (Real, format_number x) |> ewrap
  | ImagNumeral x -> Lit (Imaginary, format_number x) |> ewrap
  | FunApp (fn_kind, {name; _}, args) | CondDistApp (fn_kind, {name; _}, args)
    ->
      FunApp (trans_fn_kind fn_kind name, trans_exprs args) |> ewrap
  | GetTarget -> FunApp (StanLib ("target", FnTarget), []) |> ewrap
  | ArrayExpr eles ->
      FunApp (CompilerInternal FnMakeArray, trans_exprs eles) |> ewrap
  | RowVectorExpr eles ->
      FunApp (CompilerInternal FnMakeRowVec, trans_exprs eles) |> ewrap
  | Indexed (lhs, indices) ->
      Indexed (trans_expr lhs, List.map ~f:trans_idx indices) |> ewrap
  | TupleProjection (lhs, i) -> TupleProjection (trans_expr lhs, i) |> ewrap
  | TupleExpr eles ->
      FunApp (CompilerInternal FnMakeTuple, trans_exprs eles) |> ewrap
  | Promotion (e, (ty, ad)) -> Promotion (trans_expr e, ty, ad) |> ewrap

and trans_idx = function
  | Ast.All -> All
  | Ast.Upfrom e -> Upfrom (trans_expr e)
  | Ast.Downfrom e -> Between (Expr.Helpers.loop_bottom, trans_expr e)
  | Ast.Between (lb, ub) -> Between (trans_expr lb, trans_expr ub)
  | Ast.Single e -> (
      match e.emeta.type_ with
      | UInt -> Single (trans_expr e)
      | UArray _ -> MultiIndex (trans_expr e)
      | _ ->
          Common.ICE.(
            internal_errorf "Expecting int or array, got %t"
              [UnsizedType.pp $ e.emeta.type_]) [@coverage off])

and trans_exprs exprs = List.map ~f:trans_expr exprs

let trans_sizedtype = SizedType.map trans_expr
let trans_arg (adtype, ut, ident) = (adtype, ident.Ast.name, ut)

let truncate_dist ud_dists (id : Ast.identifier)
    (ast_obs : Ast.typed_expression) ast_args t =
  let cdf_suffix = "_lcdf" in
  let ccdf_suffix = "_lccdf" in
  let find_function_info sfx =
    let name = id.name ^ sfx in
    match List.find_opt ~f:(fun (n, _) -> String.equal name n) ud_dists with
    | Some (name, tp) -> (Ast.UserDefined FnPlain, name, tp)
    | None ->
        ( Ast.StanLib FnPlain
        , name
        , if Stan_math_signatures.is_stan_math_function_name (id.name ^ "_lpmf")
          then UnsizedType.UInt
          else UnsizedType.UReal (* close enough *) ) in
  (* A call that this function adds, with its result type and the adlevel of its
     arguments. *)
  let app type_ loc kind args =
    let adlevel =
      UnsizedType.lub_ad_type (List.map ~f:Expr.Typed.adlevel_of args)
      |> Option.get in
    Expr.
      { pattern= FunApp (kind, args)
      ; meta= Typed.Meta.create ~type_ ~adlevel ~loc () } in
  let targetme loc (e : Expr.Typed.t) =
    { Stmt.meta= loc
    ; pattern= TargetPE (app e.meta.type_ e.meta.loc (Operator PMinus) [e]) }
  in
  let trunc cond_op extrema (x : Expr.Typed.t) y =
    let smeta = x.meta.loc in
    let ast_obs =
      if UnsizedType.is_container ast_obs.Ast.emeta.type_ then
        Ast.mk_typed_expression
          ~expr:
            (FunApp
               ( Ast.StanLib FnPlain
               , Ast.{name= extrema; id_loc= smeta}
               , [ast_obs] ))
          ~loc:smeta ~type_:UnsizedType.UReal ~ad_level:ast_obs.emeta.ad_level
      else ast_obs in
    { Stmt.meta= smeta
    ; pattern=
        IfElse
          ( app UInt smeta (Operator cond_op) [trans_expr ast_obs; x]
          , { Stmt.meta= smeta
            ; pattern= TargetPE (Expr.Helpers.float Float.neg_infinity) }
          , Some y ) } in
  let funapp (meta : Expr.Typed.Meta.t) kind name args =
    app UReal meta.loc (trans_fn_kind kind name) args in
  let maybe_promote_to_real tp lb : Expr.Typed.t =
    match (tp, Expr.Typed.type_of lb) with
    | UnsizedType.UInt, _ -> lb
    | _, UInt ->
        { pattern= Promotion (lb, UReal, lb.meta.adlevel)
        ; meta= {lb.meta with type_= UReal} }
    | _ -> lb in
  let inclusive_bound tp (lb : Expr.Typed.t) =
    if UnsizedType.is_int_type tp then
      app UInt lb.meta.loc (Operator Minus) [lb; Expr.Helpers.one]
    else maybe_promote_to_real tp lb in
  let size_adjust (e : Expr.Typed.t) =
    if
      (not (UnsizedType.is_container ast_obs.Ast.emeta.type_))
      || List.exists
           ~f:(fun (i : Ast.typed_expression) ->
             UnsizedType.is_container i.emeta.type_)
           ast_args
    then e
    else
      (* Container y but scalar args - need to multiply by size(y) *)
      let trans_ast_obs = trans_expr ast_obs in
      let length =
        Expr.Helpers.internal_funapp FnLength [trans_ast_obs]
          {Expr.Typed.Meta.empty with loc= trans_ast_obs.meta.loc} in
      app UReal e.meta.loc (Operator Times) [e; length] in
  match t with
  | Ast.NoTruncate -> []
  | TruncateUpFrom lb ->
      let fk, fn, tp = find_function_info ccdf_suffix in
      let lb = trans_expr lb in
      [ trunc Less "min" lb
          (targetme lb.meta.loc
             (size_adjust
                (funapp lb.meta fk fn
                   (inclusive_bound tp lb :: trans_exprs ast_args)))) ]
  | TruncateDownFrom ub ->
      let fk, fn, tp = find_function_info cdf_suffix in
      let ub = trans_expr ub in
      [ trunc Greater "max" ub
          (targetme ub.meta.loc
             (size_adjust
                (funapp ub.meta fk fn
                   (maybe_promote_to_real tp ub :: trans_exprs ast_args)))) ]
  | TruncateBetween (lb, ub) ->
      let fk, fn, tp = find_function_info cdf_suffix in
      let lb, ub = (trans_expr lb, trans_expr ub) in
      let expr args =
        funapp ub.meta (Ast.StanLib FnPlain) "log_diff_exp"
          [ funapp ub.meta fk fn (maybe_promote_to_real tp ub :: args)
          ; funapp ub.meta fk fn (inclusive_bound tp lb :: args) ] in
      let statement =
        match
          List.find_index
            ~f:(fun (e : Ast.typed_expression) ->
              UnsizedType.is_container e.emeta.type_)
            ast_args
        with
        (* If any of the arguments (besides the data) are vectors, need to
           generate a loop This can go away if
           https://github.com/stan-dev/stan/issues/1154 is implemented *)
        | Some i ->
            let ast_args = trans_exprs ast_args in
            (* avoid recomputing in each iteration of the loop *)
            let temp_decls, ast_args, symbol_reset =
              Stmt.Helpers.temp_vars ast_args in
            let bound =
              let e = List.nth ast_args i in
              Expr.Helpers.internal_funapp FnLength [e]
                {e.meta with type_= UnsizedType.UInt} in
            let bodyfn (idx : Expr.Typed.t) =
              let args =
                List.map
                  ~f:(fun (e : Expr.Typed.t) ->
                    if UnsizedType.is_container e.meta.type_ then
                      Expr.Helpers.add_int_index e (Index.Single idx)
                    else e)
                  ast_args in
              targetme ub.meta.loc (size_adjust (expr args)) in
            let loop = Stmt.Helpers.mk_for bound bodyfn ub.meta.loc in
            symbol_reset ();
            Stmt.{pattern= Block (temp_decls @ [loop]); meta= loop.meta}
        | None ->
            targetme ub.meta.loc (size_adjust (expr (trans_exprs ast_args)))
      in
      [trunc Less "min" lb (trunc Greater "max" ub statement)]

let unquote s =
  if s.[0] = '"' && s.[String.length s - 1] = '"' then
    String.drop_last 1 (String.drop_first 1 s)
  else s

let trans_printables mloc (ps : Ast.typed_expression Ast.printable list) =
  List.map
    ~f:(function
      | Ast.PString s ->
          { (Expr.Helpers.str (unquote s)) with
            meta=
              Expr.Typed.Meta.create ~type_:UReal ~loc:mloc ~adlevel:DataOnly ()
          }
      | Ast.PExpr e -> trans_expr e
      | Ast.PStringParam {name; _} ->
          Common.ICE.internal_error
            ("String parameter " ^ name ^ " was not replaced during inlining")
          [@coverage off])
    ps

(* -- Inlining of --stdlib check helpers ------------------------------------ *)

(* A void function with [string] parameters is never lowered on its own: each
   call is inlined, with the [string] parameters replaced by the literals that
   the call passes. So no [string] type reaches the MIR. *)

type string_helper =
  { params:
      [ `Arg of UnsizedType.autodifftype * UnsizedType.t * Ast.identifier
      | `Str of Ast.identifier ]
      list
  ; body: Ast.typed_statement }

(* The string helpers of the program, set by [trans_prog] *)
let string_helpers : string_helper String.Map.t ref = ref String.Map.empty

(* How deeply inlined calls are nested. The typechecker rejects recursive
   helpers, so this is only a guard. *)
let inline_depth = ref 0

type subst_entry =
  | Rename of Ast.identifier  (** a local variable of the helper *)
  | Replace of Ast.typed_expression  (** a parameter of the helper *)

type subst =
  { values: subst_entry String.Map.t
  ; strings: string String.Map.t  (** [string] parameter -> quoted literal *) }

let quote s = "\"" ^ s ^ "\""

(** Join adjacent string literals, so that ["normal_lpdf", ": ", "Scale"]
    becomes ["normal_lpdf: Scale"] *)
let rec merge_string_literals = function
  | Ast.PString a :: Ast.PString b :: rest ->
      merge_string_literals (Ast.PString (quote (unquote a ^ unquote b)) :: rest)
  | p :: rest -> p :: merge_string_literals rest
  | [] -> []

let rec subst_expr values (e : Ast.typed_expression) =
  match e.expr with
  | Variable id when not (UnsizedType.is_fun_type e.emeta.type_) -> (
      match String.Map.find_opt id.name values with
      | Some (Rename id') -> {e with expr= Variable id'}
      | Some (Replace e') -> e'
      | None -> e)
  | _ -> {e with expr= Ast.map_expression (subst_expr values) e.expr}

let rec subst_lval values (lv : Ast.typed_lval) =
  let lval =
    match lv.lval with
    | Ast.LVariable id -> (
        match String.Map.find_opt id.name values with
        | Some (Rename id') -> Ast.LVariable id'
        | _ -> LVariable id)
    | LIndexed (l, idcs) ->
        LIndexed
          ( subst_lval values l
          , List.map ~f:(Ast.map_index (subst_expr values)) idcs )
    | LTupleProjection (l, i) -> LTupleProjection (subst_lval values l, i) in
  {lv with lval}

(** Give a local variable of an inlined helper a fresh name *)
let rename_local env (id : Ast.identifier) =
  let id' =
    {id with name= Common.Gensym.next ~prefix:(id.name ^ "_inline") ()} in
  ( id'
  , {env with values= String.Map.add env.values ~key:id.name ~data:(Rename id')}
  )

(** Substitute into the body of an inlined helper. Returns the environment for
    the statements that follow, which includes the variables that [s] declares.
*)
let rec subst_stmt env (s : Ast.typed_statement) =
  let sub_e = subst_expr env.values in
  let printables =
    List.map ~f:(function
      | Ast.PExpr e -> Ast.PExpr (sub_e e)
      | PString lit -> PString lit
      | PStringParam id -> PString (String.Map.find id.name env.strings)) in
  let stmt (stmt : _ Ast.statement) = {s with stmt} in
  match s.stmt with
  | Print ps -> (env, stmt (Print (merge_string_literals (printables ps))))
  | Reject ps -> (env, stmt (Reject (merge_string_literals (printables ps))))
  | FatalError ps ->
      (env, stmt (FatalError (merge_string_literals (printables ps))))
  | StrFunApp (kind, id, ps, locs) ->
      (env, stmt (StrFunApp (kind, id, printables ps, locs)))
  | VarDecl ({decl_type; transformation; variables; _} as decl) ->
      let decl_type = SizedType.map sub_e decl_type in
      let transformation = Transformation.map sub_e transformation in
      let env, variables =
        List.fold_left_map variables ~init:env
          ~f:(fun env Ast.{identifier; initial_value} ->
            let initial_value =
              Option.map ~f:(subst_expr env.values) initial_value in
            let identifier, env = rename_local env identifier in
            (env, Ast.{identifier; initial_value})) in
      (env, stmt (VarDecl {decl with decl_type; transformation; variables}))
  | For {loop_variable; lower_bound; upper_bound; loop_body} ->
      let lower_bound = sub_e lower_bound and upper_bound = sub_e upper_bound in
      let loop_variable, body_env = rename_local env loop_variable in
      let loop_body = snd (subst_stmt body_env loop_body) in
      (env, stmt (For {loop_variable; lower_bound; upper_bound; loop_body}))
  | ForEach (loop_variable, iteratee, body) ->
      let iteratee = sub_e iteratee in
      let loop_variable, body_env = rename_local env loop_variable in
      ( env
      , stmt (ForEach (loop_variable, iteratee, snd (subst_stmt body_env body)))
      )
  | Block stmts -> (env, stmt (Block (subst_stmts env stmts)))
  | Profile (name, stmts) -> (env, stmt (Profile (name, subst_stmts env stmts)))
  | _ ->
      ( env
      , stmt
          (Ast.map_statement sub_e
             (fun s -> snd (subst_stmt env s))
             (subst_lval env.values) s.stmt) )

and subst_stmts env stmts =
  snd (List.fold_left_map stmts ~init:env ~f:subst_stmt)

(** An argument that can replace its parameter in the inlined body without
    changing what the body computes *)
let rec is_trivial_arg (e : Ast.typed_expression) =
  match e.expr with
  | Variable _ | IntNumeral _ | RealNumeral _ | ImagNumeral _ -> true
  | Promotion (e, _) | Paren e -> is_trivial_arg e
  | _ -> false

(** These types signal the context for a declaration during statement
    translation. They are only interpreted by trans_decl.*)
type transform_action = Check | Constrain | IgnoreTransform

type decl_context =
  {transform_action: transform_action; dadlevel: UnsizedType.autodifftype}

let same_shape decl_id decl_var id var meta =
  if UnsizedType.is_scalar_type (Expr.Typed.type_of var) then []
  else
    [ Stmt.
        { pattern=
            NRFunApp
              ( StanLib ("check_matching_dims", FnPlain)
              , Expr.Helpers.
                  [str "constraint"; str decl_id; decl_var; str id; var] )
        ; meta } ]

let check_transform_shape decl_id decl_var meta = function
  | Transformation.Offset e -> same_shape decl_id decl_var "offset" e meta
  | Multiplier e -> same_shape decl_id decl_var "multiplier" e meta
  | Lower e -> same_shape decl_id decl_var "lower" e meta
  | Upper e -> same_shape decl_id decl_var "upper" e meta
  | OffsetMultiplier (e1, e2) ->
      same_shape decl_id decl_var "offset" e1 meta
      @ same_shape decl_id decl_var "multiplier" e2 meta
  | LowerUpper (e1, e2) ->
      same_shape decl_id decl_var "lower" e1 meta
      @ same_shape decl_id decl_var "upper" e2 meta
  | Covariance | Correlation | CholeskyCov | CholeskyCorr | Ordered
   |PositiveOrdered | Simplex | UnitVector | SumToZero | Identity
   |TupleTransformation _ | StochasticRow | StochasticColumn ->
      []

let copy_indices indexed (var : Expr.Typed.t) =
  if UnsizedType.is_scalar_type var.meta.type_ then var
  else
    match Expr.Helpers.collect_indices indexed with
    | [] -> var
    | indices ->
        Expr.
          { pattern= Indexed (var, indices)
          ; meta=
              { var.meta with
                type_= Expr.Helpers.infer_type_of_indexed var.meta.type_ indices
              } }

let extract_transform_args var = function
  | Transformation.Lower a | Upper a -> [copy_indices var a]
  | Offset a -> [copy_indices var a; {a with Expr.pattern= Lit (Int, "1")}]
  | Multiplier a -> [{a with pattern= Lit (Int, "0")}; copy_indices var a]
  | LowerUpper (a1, a2) | OffsetMultiplier (a1, a2) ->
      [copy_indices var a1; copy_indices var a2]
  | Covariance | Correlation | CholeskyCov | CholeskyCorr | Ordered
   |PositiveOrdered | Simplex | UnitVector | SumToZero | Identity
   |TupleTransformation _ | StochasticRow | StochasticColumn ->
      []

(** Allows [shrink_helper] to operate either on each dimension independently or
    on both matrix dimensions at once *)
type size_change =
  | Univariate of (Expr.Typed.t -> Expr.Typed.t)
  | Multivariate of (Expr.Typed.t -> Expr.Typed.t -> Expr.Typed.t)

(** We need to compute somewhat arbitrary new sizes for the unconstrained
    parameters. This function handles the primary cases:

    - A vector of size N is transformed to a vector of size (f N)
    - A matrix of size N x M is transformed to a vector of size (f N) x (f_d2 M)
    - A matrix of size N x N is transformed to a vector of size (f N M)
    - Arrays of the above are handled recursively *)
let rec shrink_helper (f : size_change) f_d2 st =
  let f_assert_univariate d =
    match f with
    | Univariate f -> f d
    | Multivariate _ ->
        Common.ICE.(
          internal_errorf
            "To shrink a vector, the first argument must be a univariate \
             function, got: %t"
            [SizedType.pp Expr.Typed.pp $ st]) [@coverage off] in
  match st with
  | SizedType.SArray (t, d) -> SizedType.SArray (shrink_helper f f_d2 t, d)
  | SVector (mem_pattern, d) -> SVector (mem_pattern, f_assert_univariate d)
  | SRowVector (mem_pattern, d) ->
      SRowVector (mem_pattern, f_assert_univariate d)
  | SMatrix (mem_pattern, d1, d2) -> (
      match f with
      | Univariate f_d1 -> SMatrix (mem_pattern, f_d1 d1, f_d2 d2)
      | Multivariate f -> SVector (mem_pattern, f d1 d2))
  | SInt | SReal | SComplex | STuple _ | SComplexRowVector _
   |SComplexVector _ | SComplexMatrix _ ->
      Common.ICE.(
        internal_errorf "Expecting SVector or SMatrix, got %t"
          [SizedType.pp Expr.Typed.pp $ st]) [@coverage off]

let rec transform_sizedtype transformation sizedtype =
  (* Functions for computing the new sizetype after some transformation *)
  let shrink_eigen_mat f st =
    (* Matrices become vectors, with size computed by [f] *)
    shrink_helper (Multivariate f) Fun.id st in
  let shrink_eigen_vec f st =
    (* Matrices are mapped to vectors, only depending on their first dimension
       for sizing *)
    shrink_eigen_mat (fun x _ -> f x) st in
  let shrink_eigen f1 f2 st =
    (* Types don't change, just sizes *)
    shrink_helper (Univariate f1) f2 st in
  (* Helper functions for computing the new sizes *)
  let minus_one d = Expr.Helpers.(binop d Minus (int 1)) in
  let k_choose_2 k =
    Expr.Helpers.(binop (binop k Times (binop k Minus (int 1))) Divide (int 2))
  in
  match transformation with
  | Transformation.Identity | Lower _ | Upper _
   |LowerUpper (_, _)
   |Offset _ | Multiplier _
   |OffsetMultiplier (_, _)
   |Ordered | PositiveOrdered | UnitVector ->
      sizedtype
  | TupleTransformation tms ->
      let _, dims = SizedType.get_array_dims sizedtype in
      let subtypes_transforms = Utils.zip_stuple_trans_exn sizedtype tms in
      (* NB: [build_sarray] is a no-op if this was not originally an array *)
      SizedType.build_sarray dims
        (SizedType.STuple
           (List.map subtypes_transforms ~f:(fun (st, trans) ->
                transform_sizedtype trans st)))
  | SumToZero -> shrink_eigen minus_one minus_one sizedtype
  | Simplex | StochasticColumn -> shrink_eigen minus_one Fun.id sizedtype
  | StochasticRow -> shrink_eigen Fun.id minus_one sizedtype
  | CholeskyCorr | Correlation -> shrink_eigen_vec k_choose_2 sizedtype
  | Covariance ->
      shrink_eigen_vec
        (fun k -> Expr.Helpers.(binop k Plus (k_choose_2 k)))
        sizedtype
  | CholeskyCov ->
      (* choose(N, 2) + (M - N) * N *)
      shrink_eigen_mat
        (fun m n ->
          Expr.Helpers.(
            binop
              (binop (k_choose_2 n) Plus n)
              Plus
              (binop (binop m Minus n) Times n)))
        sizedtype

let rec check_decl var decl_type' decl_trans smeta adlevel =
  let check_tuple var trans_subtypes =
    List.concat_mapi
      ~f:(fun i (decl_type', decl_trans) ->
        let var = Expr.Helpers.add_tuple_index var (i + 1) in
        check_decl var decl_type' decl_trans smeta adlevel)
      trans_subtypes in
  match decl_trans with
  | Transformation.LowerUpper (lb, ub) ->
      check_decl var decl_type' (Lower lb) smeta adlevel
      @ check_decl var decl_type' (Upper ub) smeta adlevel
  | TupleTransformation transforms when Transformation.has_check decl_trans ->
      let _, dims = SizedType.get_array_dims decl_type' in
      let subtypes_transforms =
        Utils.zip_stuple_trans_exn decl_type' transforms in
      if List.is_empty dims then check_tuple var subtypes_transforms
      else
        [ Stmt.Helpers.mk_nested_for (List.rev dims)
            (fun loopvars ->
              let var =
                List.fold_left ~f:Expr.Helpers.add_int_index ~init:var
                  (List.map ~f:(fun e -> Index.Single e) (List.rev loopvars))
              in
              Stmt.
                { meta= smeta
                ; pattern= Block (check_tuple var subtypes_transforms) })
            smeta ]
  | _ when Transformation.has_check decl_trans ->
      let check_id id =
        let var_name = Fmt.str "%a" Expr.Typed.pp id in
        let args = extract_transform_args id decl_trans in
        Stmt.Helpers.internal_nrfunapp
          (FnCheck {trans= decl_trans; var_name; var= id})
          args smeta in
      [check_id var]
  | _ -> []

let rec check_transformed_sizedtype transform_action tr name st =
  let validate_dim_expr fn n e =
    let check te =
      [ Stmt.Helpers.internal_nrfunapp fn
          Expr.Helpers.
            [ str name; str (Fmt.str "%a" Pretty_printing.pp_typed_expression e)
            ; te ]
          te.meta.loc ] in
    match (fn, e) with
    | Internal_fun.FnValidateSize, Ast.{expr= IntNumeral i; _}
      when Float.of_string i >= 0. ->
        ([], trans_expr e)
    | FnValidateSizePositive, {expr= IntNumeral i; _}
      when Float.of_string i >= 1. ->
        ([], trans_expr e)
    | FnValidateSizeUnitVector, {expr= IntNumeral i; _}
      when Float.of_string i >= 2. ->
        ([], trans_expr e)
    | _, ({expr= IntNumeral _; _} | {expr= Variable _; _}) ->
        let e = trans_expr e in
        (check e, e)
    | _ ->
        let te = trans_expr e in
        let decl_name =
          name
          |> String.replace_all ~sub:"[]" ~by:"_brack"
          |> String.replace_all ~sub:"." ~by:"_dot" in
        let decl_id = Fmt.str "%s_%ddim__" decl_name n in
        let decl =
          { Stmt.pattern=
              Decl
                { decl_type= Sized SInt
                ; decl_id
                ; decl_annotations= []
                ; decl_adtype= DataOnly
                ; initialize= Assign te }
          ; meta= te.meta.loc } in
        let var =
          Expr.
            { pattern= Var decl_id
            ; meta=
                Typed.Meta.
                  { type_= e.Ast.emeta.type_
                  ; adlevel= e.emeta.ad_level
                  ; loc= e.emeta.loc } } in
        (decl :: check var, var) in
  let rec go n = function
    | SizedType.(SInt | SReal | SComplex) as t -> ([], t)
    | SVector (mem_pattern, s) ->
        let fn =
          match (transform_action, tr) with
          | Constrain, (Transformation.Simplex | SumToZero) ->
              Internal_fun.FnValidateSizePositive
          | Constrain, UnitVector -> FnValidateSizeUnitVector
          | _ -> FnValidateSize in
        let l, s = validate_dim_expr fn n s in
        (l, SizedType.SVector (mem_pattern, s))
    | SRowVector (mem_pattern, s) ->
        let l, s = validate_dim_expr FnValidateSize n s in
        (l, SizedType.SRowVector (mem_pattern, s))
    | SComplexRowVector s ->
        let l, s = validate_dim_expr FnValidateSize n s in
        (l, SizedType.SComplexRowVector s)
    | SComplexVector s ->
        let l, s = validate_dim_expr FnValidateSize n s in
        (l, SizedType.SComplexVector s)
    | SMatrix (mem_pattern, r, c) ->
        let fn1, fn2 =
          match (transform_action, tr) with
          | Constrain, Transformation.SumToZero ->
              ( Internal_fun.FnValidateSizePositive
              , Internal_fun.FnValidateSizePositive )
          | Constrain, StochasticColumn ->
              (FnValidateSizePositive, FnValidateSize)
          | Constrain, StochasticRow -> (FnValidateSize, FnValidateSizePositive)
          | _ -> (FnValidateSize, FnValidateSize) in
        let l1, r = validate_dim_expr fn1 n r in
        let l2, c = validate_dim_expr fn2 (n + 1) c in
        let cf_cov =
          match (transform_action, tr) with
          | Constrain, CholeskyCov ->
              [ { Stmt.pattern=
                    NRFunApp
                      ( StanLib ("check_greater_or_equal", FnPlain)
                      , Expr.Helpers.
                          [ str ("cholesky_factor_cov " ^ name)
                          ; str
                              "num rows (must be greater or equal to num cols)"
                          ; r; c ] )
                ; meta= r.Expr.meta.Expr.Typed.Meta.loc } ]
          | _ -> [] in
        (l1 @ l2 @ cf_cov, SizedType.SMatrix (mem_pattern, r, c))
    | SComplexMatrix (r, c) ->
        let l1, r = validate_dim_expr FnValidateSize n r in
        let l2, c = validate_dim_expr FnValidateSize (n + 1) c in
        (l1 @ l2, SizedType.SComplexMatrix (r, c))
    | SArray (t, s) ->
        let l, s = validate_dim_expr FnValidateSize n s in
        let ll, t = go (n + 1) t in
        (l @ ll, SizedType.SArray (t, s))
    | STuple subtypes ->
        let former_array_indices =
          String.concat ~sep:"" (List.init ~len:(n - 1) ~f:(fun _ -> "[]"))
        in
        let stmts, subtypes' =
          List.split
            (List.mapi
               Utils.(zip_subtypes_tuple_trans_exn subtypes tr)
               ~f:(fun ix (st, trans) ->
                 check_transformed_sizedtype transform_action trans
                   (name ^ former_array_indices ^ "." ^ Int.to_string (ix + 1))
                   st)) in
        (List.concat stmts, SizedType.STuple subtypes') in
  go 1 st

let check_sizedtype name st =
  check_transformed_sizedtype IgnoreTransform Transformation.Identity name st

(* The statements that constrain and check a variable, given its context *)
let var_constrain_check_stmts dconstrain loc adlevel decl_id decl_var trans
    type_ =
  match (dconstrain, type_) with
  | Some Constrain, Type.Sized _ ->
      check_transform_shape decl_id decl_var loc trans
  | Some Check, Type.Sized st ->
      check_transform_shape decl_id decl_var loc trans
      @ check_decl decl_var st trans loc adlevel
  | _ -> []

let create_decl_with_assign decl_id declc decl_type initial_value
    decl_annotations transform smeta =
  let rhs = Option.map ~f:trans_expr initial_value in
  let decl_adtype =
    UnsizedType.fill_adtype_for_type declc.dadlevel (Type.to_unsized decl_type)
  in
  let decl_var =
    Expr.
      { pattern= Var decl_id
      ; meta=
          Typed.Meta.create ~adlevel:decl_adtype ~loc:smeta
            ~type_:(Type.to_unsized decl_type)
            () } in
  let decl =
    Stmt.
      { pattern=
          Decl
            { decl_adtype
            ; decl_id
            ; decl_type
            ; initialize= Default
            ; decl_annotations }
      ; meta= smeta } in
  let rhs_assignment =
    Option.map
      ~f:(fun (e : Expr.Typed.t) ->
        Stmt.
          { pattern= Assignment (Stmt.Helpers.lvariable decl_id, e.meta.type_, e)
          ; meta= smeta })
      rhs
    |> Option.to_list in
  if Utils.is_user_ident decl_id then
    (decl :: rhs_assignment)
    @ var_constrain_check_stmts (Some declc.transform_action) smeta decl_adtype
        decl_id decl_var transform decl_type
  else decl :: rhs_assignment

let unwrap_block_or_skip = function
  | [({Stmt.pattern= Block _; _} as b)] -> Some b
  | [{pattern= Skip; _}] -> None
  | x ->
      Common.ICE.(
        internal_errorf "Expecting a block or skip, not %t"
          [Fmt.list Stmt.Located.pp $ x]) [@coverage off]

let index_tuple (e : Ast.typed_expression) i =
  let emeta =
    match (e.emeta.type_, e.emeta.ad_level) with
    | UnsizedType.UTuple ts, UnsizedType.TupleAD ads ->
        Ast.{type_= List.nth ts i; ad_level= List.nth ads i; loc= e.emeta.loc}
    | _ ->
        Common.ICE.(
          internal_errorf
            "Attempted to index into a non-tuple %t during lowering"
            [Pretty_printing.pp_typed_expression $ e]) [@coverage off] in
  Ast.{expr= TupleProjection (e, i + 1); emeta}

let rec trans_stmt ud_dists (declc : decl_context) (ts : Ast.typed_statement) =
  let stmt_typed = ts.stmt and smeta = ts.smeta.loc in
  let trans_stmt =
    trans_stmt ud_dists {declc with transform_action= IgnoreTransform} in
  let trans_single_stmt s =
    match trans_stmt s with
    | [s] -> s
    | s -> Stmt.{pattern= SList s; meta= smeta} in
  let swrap pattern = [Stmt.{meta= smeta; pattern}] in
  let mloc = smeta in
  match stmt_typed with
  | Ast.Assignment {assign_lhs= LTuplePack {lvals; _}; assign_rhs; assign_op} ->
      trans_packed_assign smeta trans_stmt lvals assign_rhs assign_op
  | Ast.Assignment {assign_lhs= LValue lhs; assign_rhs; assign_op} ->
      trans_single_assignment smeta lhs assign_rhs assign_op
  | Ast.NRFunApp (fn_kind, {name; _}, args) ->
      NRFunApp (trans_fn_kind fn_kind name, trans_exprs args) |> swrap
  | Ast.StrFunApp (_, id, ps, _) ->
      inline_string_helper ud_dists declc smeta id ps
  | Ast.TargetPE e -> TargetPE (trans_expr e) |> swrap
  | Ast.JacobianPE e -> JacobianPE (trans_expr e) |> swrap
  | Ast.Tilde {arg; distribution; args; truncation; kind} ->
      let sfx =
        match kind with
        | UserDefined (FnDist (Density, _)) | StanLib (FnDist (Density, _)) ->
            "_lpdf"
        | UserDefined (FnDist (Mass, _)) | StanLib (FnDist (Mass, _)) -> "_lpmf"
        | _ ->
            Common.ICE.internal_errorf
              "Impossible: tilde with non-distribution after typechecking, \
               dist %s kind %s"
              [ distribution.name
              ; Ast.sexp_of_fun_kind kind |> Sexplib0.Sexp.to_string_hum ]
            [@coverage off] in
      let name = distribution.name ^ sfx in
      let add_dist =
        let adlevel =
          if
            UnsizedType.any_autodiff
              (List.map
                 ~f:(fun (x : Ast.typed_expression) -> x.emeta.ad_level)
                 (arg :: args))
          then UnsizedType.AutoDiffable
          else DataOnly in
        Stmt.Pattern.TargetPE
          Expr.
            { pattern=
                FunApp (trans_fn_kind kind name, trans_exprs (arg :: args))
            ; meta= Typed.Meta.create ~type_:UReal ~loc:mloc ~adlevel () } in
      swrap add_dist @ truncate_dist ud_dists distribution arg args truncation
  | Ast.Print ps ->
      NRFunApp (CompilerInternal FnPrint, trans_printables smeta ps) |> swrap
  | Ast.Reject ps ->
      NRFunApp (CompilerInternal FnReject, trans_printables smeta ps) |> swrap
  | Ast.FatalError ps ->
      NRFunApp (CompilerInternal FnFatalError, trans_printables smeta ps)
      |> swrap
  | Ast.IfThenElse _ ->
      (* An else-if chain nests each IfThenElse in the else branch of the one
         before it. Walk down the chain with a loop, then translate it from the
         last branch up, in the order of the recursive form: the else branch,
         then the then branch, then the condition. A long chain then needs no
         more stack than one if-else. *)
      let rec descend (s : Ast.typed_statement) outer =
        match s.stmt with
        | Ast.IfThenElse (cond, ifb, Some ({stmt= Ast.IfThenElse _; _} as next))
          ->
            descend next ((s.smeta.loc, cond, ifb) :: outer)
        | Ast.IfThenElse (cond, ifb, elseb) ->
            (s.smeta.loc, cond, ifb, elseb, outer)
        | _ ->
            Common.ICE.internal_error "Expected an if-else statement"
            [@coverage off] in
      (* A branch that translates to several statements becomes an SList located
         at its own if-else, as in trans_single_stmt. *)
      let single meta s =
        match trans_stmt s with [s] -> s | s -> Stmt.{pattern= SList s; meta}
      in
      let meta, cond, ifb, elseb, outer = descend ts [] in
      let last =
        let elseb = Option.map ~f:(single meta) elseb in
        let ifb = single meta ifb in
        Stmt.{meta; pattern= IfElse (trans_expr cond, ifb, elseb)} in
      [ List.fold_left outer ~init:last ~f:(fun elseb (meta, cond, ifb) ->
            let ifb = single meta ifb in
            Stmt.{meta; pattern= IfElse (trans_expr cond, ifb, Some elseb)}) ]
  | Ast.While (cond, body) ->
      While (trans_expr cond, trans_single_stmt body) |> swrap
  | Ast.For {loop_variable; lower_bound; upper_bound; loop_body} ->
      let body =
        match trans_single_stmt loop_body with
        | {pattern= Block _; _} as b -> b
        | x -> {x with pattern= Block [x]} in
      For
        { loopvar= loop_variable.Ast.name
        ; lower= trans_expr lower_bound
        ; upper= trans_expr upper_bound
        ; body }
      |> swrap
  | Ast.ForEach (loopvar, iteratee, body) ->
      let iteratee' = trans_expr iteratee in
      let body_stmts =
        match trans_single_stmt body with
        | {pattern= Block body_stmts; _} -> body_stmts
        | b -> [b] in
      let decl_type =
        match Expr.Typed.type_of iteratee' with
        | UMatrix -> UnsizedType.UReal
        | t -> Expr.Helpers.(infer_type_of_indexed t [Index.Single loop_bottom])
      in
      let decl_loopvar =
        Stmt.
          { meta= smeta
          ; pattern=
              Decl
                { decl_adtype= Expr.Typed.adlevel_of iteratee'
                ; decl_id= loopvar.name
                ; decl_type= Unsized decl_type
                ; initialize= Default
                ; decl_annotations= [] } } in
      let assignment var =
        Stmt.
          { pattern=
              Assignment (Stmt.Helpers.lvariable loopvar.name, decl_type, var)
          ; meta= smeta } in
      let bodyfn var =
        Stmt.
          { pattern= Block (decl_loopvar :: assignment var :: body_stmts)
          ; meta= smeta } in
      Stmt.Helpers.[ensure_var (for_each bodyfn) iteratee' smeta]
  | Ast.FunDef _ ->
      Common.ICE.internal_error
        "Found function definition statement outside of function block"
      [@coverage off]
  | Ast.VarDecl {decl_type; transformation; variables; annotations; is_global= _}
    ->
      List.concat_map
        ~f:(fun Ast.{identifier; initial_value} ->
          let transform = Transformation.map trans_expr transformation in
          let decl_id = identifier.Ast.name in
          let size_checks, dt = check_sizedtype decl_id decl_type in
          size_checks
          @ create_decl_with_assign decl_id declc (Type.Sized dt) initial_value
              annotations transform smeta)
        variables
  | Ast.Block stmts -> Block (List.concat_map ~f:trans_stmt stmts) |> swrap
  | Ast.Profile (name, stmts) ->
      Profile (name, List.concat_map ~f:trans_stmt stmts) |> swrap
  | Ast.Return e -> Return (Some (trans_expr e)) |> swrap
  | Ast.ReturnVoid -> Return None |> swrap
  | Ast.Break -> Break |> swrap
  | Ast.Continue -> Continue |> swrap
  | Ast.Skip -> Skip |> swrap

(** Inline a call to a --stdlib check helper. Arguments that are not trivial are
    bound to temporaries first, in order, so each is evaluated once. *)
and inline_string_helper ud_dists declc smeta (id : Ast.identifier) ps =
  let {params; body} =
    match String.Map.find_opt id.name !string_helpers with
    | Some helper -> helper
    | None ->
        Common.ICE.internal_error
          ("No string helper named " ^ id.name) [@coverage off] in
  if !inline_depth > String.Map.cardinal !string_helpers then
    Common.ICE.internal_error
      ("Recursive inlining of string helper " ^ id.name) [@coverage off];
  let bind (env, temps) param arg =
    match (param, arg) with
    | `Str (sid : Ast.identifier), Ast.PString lit ->
        ( {env with strings= String.Map.add env.strings ~key:sid.name ~data:lit}
        , temps )
    | `Arg (_, _, (fid : Ast.identifier)), Ast.PExpr e when is_trivial_arg e ->
        ( { env with
            values= String.Map.add env.values ~key:fid.name ~data:(Replace e) }
        , temps )
    | `Arg (_, ut, (fid : Ast.identifier)), Ast.PExpr (e : Ast.typed_expression)
      ->
        let temp = Common.Gensym.next ~prefix:(id.name ^ "_" ^ fid.name) () in
        let decl =
          Stmt.
            { pattern=
                Decl
                  { decl_adtype= e.emeta.ad_level
                  ; decl_id= temp
                  ; decl_type= Unsized ut
                  ; initialize= Uninit
                  ; decl_annotations= [] }
            ; meta= smeta } in
        let assign =
          Stmt.
            { pattern= Assignment (Stmt.Helpers.lvariable temp, ut, trans_expr e)
            ; meta= smeta } in
        let var =
          Ast.{e with expr= Variable {name= temp; id_loc= e.emeta.loc}} in
        ( { env with
            values= String.Map.add env.values ~key:fid.name ~data:(Replace var)
          }
        , temps @ [decl; assign] )
    | _ ->
        Common.ICE.internal_error
          ("Arguments do not match the parameters of string helper " ^ id.name)
        [@coverage off] in
  let env, temps =
    List.fold_left2 params ps
      ~init:({values= String.Map.empty; strings= String.Map.empty}, [])
      ~f:bind in
  let body = snd (subst_stmt env body) in
  incr inline_depth;
  let body =
    Fun.protect
      ~finally:(fun () -> decr inline_depth)
      (fun () ->
        trans_stmt ud_dists {declc with transform_action= IgnoreTransform} body)
  in
  let body =
    match body with [{Stmt.pattern= Block stmts; _}] -> stmts | stmts -> stmts
  in
  [Stmt.{pattern= Block (temps @ body); meta= smeta}]

and trans_packed_assign loc trans_stmt lvals rhs assign_op =
  (* TODO tuple-unpacking: could be more efficient in case where rhs is a tuple
     expr and names don't overlap *)
  let smeta =
    Ast.
      { loc
      ; flow_type= {controlflow= Incomplete Next; breaks= []; continues= false}
      } in
  let sym, reset = Common.Gensym.enter ~prefix:"unpack" in
  let rhs_type = rhs.emeta.type_ in
  let temp =
    { Stmt.pattern=
        Decl
          { decl_adtype= rhs.emeta.ad_level
          ; decl_id= sym
          ; decl_type= Unsized rhs_type
          ; initialize= Uninit
          ; decl_annotations= [] }
    ; meta= rhs.emeta.loc } in
  let assign =
    { temp with
      pattern= Assignment ((LVariable sym, []), rhs_type, trans_expr rhs) }
  in
  let temp_expr =
    Ast.{rhs with expr= Variable {name= sym; id_loc= Location_span.empty}} in
  let assigns =
    List.mapi lvals ~f:(fun i lval ->
        trans_stmt
          Ast.
            { stmt=
                Assignment
                  { assign_lhs= lval
                  ; assign_op
                  ; assign_rhs= index_tuple temp_expr i }
            ; smeta })
    |> List.concat in
  reset ();
  [Stmt.{pattern= Block (temp :: assign :: assigns); meta= loc}]

and trans_single_assignment smeta assign_lhs assign_rhs assign_op =
  let rec group_lvalue carry_idcs lv =
    (* Group up non-tuple indices e.g. x[1][2].1[3] -> x[1,2].1[3] Done by
       passing current stack of indices down until it hits a non-indexed *)
    match lv.Ast.lval with
    | LVariable _ ->
        if List.is_empty carry_idcs then lv
        else {lv with lval= LIndexed (lv, carry_idcs)}
    | LTupleProjection (lv', ix) ->
        let lv'' = {lv with lval= LTupleProjection (group_lvalue [] lv', ix)} in
        if List.is_empty carry_idcs then lv''
        else {lv with lval= LIndexed (lv'', carry_idcs)}
    | LIndexed (lv', idcs) ->
        (* When we group indices, the metadata of group-indexed LHS equals the
           metadata of the outermost indexed LHS *)
        {lv with Ast.lval= (group_lvalue (idcs @ carry_idcs) lv').lval} in
  let grouped_lhs = group_lvalue [] assign_lhs in
  let rec trans_lvalue lv =
    match lv.Ast.lval with
    | LVariable v -> Stmt.Helpers.lvariable v.name
    | LTupleProjection (lv, ix) ->
        (Stmt.Pattern.LTupleProjection (trans_lvalue lv, ix), [])
    | LIndexed (lv, idcs) ->
        let lbase, idxs = trans_lvalue lv in
        (lbase, idxs @ List.map ~f:trans_idx idcs) in
  let lhs = trans_lvalue grouped_lhs in
  (* The type of the assignee if it weren't indexed e.g. in x[1,2] it's type(x),
     and in y.2 it's type(y.2) *)
  let unindexed_type =
    match grouped_lhs.Ast.lval with
    | LVariable _ | LTupleProjection _ -> grouped_lhs.Ast.lmeta.type_
    | LIndexed (lv, _) -> lv.Ast.lmeta.type_ in
  let rhs =
    match assign_op with
    | Ast.Assign -> trans_expr assign_rhs
    | Ast.OperatorAssign op ->
        let assignee = Ast.expr_of_lvalue grouped_lhs in
        op_to_funapp op [assignee; assign_rhs] assignee.emeta.type_ in
  [{pattern= Assignment (lhs, unindexed_type, rhs); meta= smeta}]

let grad_vg_counts : int String.Map.t ref = ref String.Map.empty

let fresh_grad_vg_name fname =
  let n = Option.value (String.Map.find_opt fname !grad_vg_counts) ~default:0 in
  grad_vg_counts := String.Map.add !grad_vg_counts ~key:fname ~data:(n + 1);
  Printf.sprintf "%s_grad_%d__" fname n

let grad_tmp_counter : int ref = ref 0

let fresh_grad_tmp_name prefix =
  let n = !grad_tmp_counter in
  incr grad_tmp_counter;
  Printf.sprintf "%s_%d__" prefix n

let grad_zero_of_partial loc (ut : UnsizedType.t) (sample : Expr.Typed.t) =
  let mk_meta adlevel type_ = Expr.Typed.Meta.create ~type_ ~adlevel ~loc () in
  let mk_int n =
    Expr.{pattern= Lit (Int, Int.to_string n); meta= mk_meta DataOnly UInt} in
  let mk_zero_real =
    Expr.{pattern= Lit (Real, "0.0"); meta= mk_meta DataOnly UReal} in
  let mk_call name args rt =
    Expr.
      { pattern= FunApp (StanLib (name, FnPlain), args)
      ; meta= mk_meta DataOnly rt } in
  let promote_zero target_ut zero =
    Expr.
      { pattern= Promotion (zero, UReal, UnsizedType.AutoDiffable)
      ; meta= mk_meta UnsizedType.AutoDiffable target_ut } in
  let leaf_zero (leaf_ut : UnsizedType.t) (cur_sample : Expr.Typed.t) =
    match leaf_ut with
    | UReal -> mk_zero_real
    | UVector ->
        mk_call "rep_vector"
          [mk_zero_real; mk_call "rows" [cur_sample] UInt]
          UVector
    | URowVector ->
        mk_call "rep_row_vector"
          [mk_zero_real; mk_call "cols" [cur_sample] UInt]
          URowVector
    | UMatrix ->
        mk_call "rep_matrix"
          [ mk_zero_real
          ; mk_call "rows" [cur_sample] UInt
          ; mk_call "cols" [cur_sample] UInt ]
          UMatrix
    | _ ->
        Common.ICE.internal_error "Unexpected partial type in @grad function"
        [@coverage off] in
  let assign_zero_var (target_ut : UnsizedType.t) (rhs : Expr.Typed.t) =
    let z_name = fresh_grad_tmp_name "grad_zero" in
    let z_var =
      Expr.{pattern= Var z_name; meta= mk_meta UnsizedType.AutoDiffable target_ut}
    in
    let decl =
      Stmt.
        { pattern=
            Decl
              { decl_adtype= UnsizedType.AutoDiffable
              ; decl_type= Type.Unsized target_ut
              ; decl_id= z_name
              ; decl_annotations= []
              ; initialize= Uninit }
        ; meta= loc } in
    let assign =
      Stmt.
        { pattern=
            Assignment ((Stmt.Pattern.LVariable z_name, []), target_ut, rhs)
        ; meta= loc } in
    ([decl; assign], promote_zero target_ut z_var, z_name) in
  match ut with
  | UReal | UVector | URowVector | UMatrix ->
      ([], promote_zero ut (leaf_zero ut sample))
  | UArray UReal ->
      let zero =
        mk_call "rep_array"
          [mk_zero_real; mk_call "size" [sample] UInt]
          ut in
      ([], promote_zero ut zero)
  | UArray _ ->
      let init_stmts, z_var, z_name = assign_zero_var ut sample in
      let rec zero_in_place indices (cur_ut : UnsizedType.t)
          (cur_sample : Expr.Typed.t) =
        match cur_ut with
        | UArray inner ->
            let i_name = fresh_grad_tmp_name "grad_idx" in
            let i_var =
              Expr.{pattern= Var i_name; meta= mk_meta DataOnly UInt} in
            let next_idx = indices @ [Index.Single i_var] in
            let next_sample =
              Expr.
                { pattern= Indexed (cur_sample, [Index.Single i_var])
                ; meta= mk_meta cur_sample.meta.adlevel inner } in
            let body = zero_in_place next_idx inner next_sample in
            Stmt.
              { pattern=
                  For
                    { loopvar= i_name
                    ; lower= mk_int 1
                    ; upper= mk_call "size" [cur_sample] UInt
                    ; body }
              ; meta= loc }
        | _ ->
            Stmt.
              { pattern=
                  Assignment
                    ( (Stmt.Pattern.LVariable z_name, indices)
                    , ut
                    , leaf_zero cur_ut cur_sample )
              ; meta= loc } in
      (init_stmts @ [zero_in_place [] ut sample], z_var)
  | _ ->
      Common.ICE.internal_error "Unexpected partial type in @grad function"
      [@coverage off]

let rewrite_grad_returns partial_samples (s : Stmt.Located.t) =
  let make_tuple (meta : Expr.Typed.Meta.t) (args : Expr.Typed.t list) =
    let tuple_ad =
      UnsizedType.TupleAD
        (List.map args ~f:(fun (e : Expr.Typed.t) -> e.meta.adlevel)) in
    let tuple_ty =
      UnsizedType.UTuple
        (List.map args ~f:(fun (e : Expr.Typed.t) -> e.meta.type_)) in
    Stmt.Pattern.Return
      (Some
         Expr.
           { pattern= FunApp (CompilerInternal FnMakeTuple, args)
           ; meta= {meta with type_= tuple_ty; adlevel= tuple_ad} }) in
  let rec rw (stmt : Stmt.Located.t) =
    let pattern =
      match stmt.pattern with
      | Return
          (Some
             Expr.
               { pattern= FunApp (StanLib ("with_grad", FnPlain), args)
               ; meta= rmeta }) ->
          make_tuple rmeta args
      | Return (Some e) ->
          let prep_lists, zeros =
            List.map partial_samples ~f:(fun (ut, sample) ->
                grad_zero_of_partial stmt.meta ut sample)
            |> List.split in
          let prep_stmts = List.concat prep_lists in
          let ret_stmt =
            Stmt.{pattern= make_tuple e.meta (e :: zeros); meta= stmt.meta} in
          if List.is_empty prep_stmts then ret_stmt.pattern
          else Stmt.Pattern.Block (prep_stmts @ [ret_stmt])
      | other -> Stmt.Pattern.map Fun.id rw other in
    Stmt.{stmt with pattern} in
  rw s

let trans_fun_def ud_dists (ts : Ast.typed_statement) =
  match ts.stmt with
  | Ast.FunDef {returntype; funname; arguments; annotations; body; _} -> (
      let fdargs = List.map ~f:trans_arg arguments in
      let raw_body =
        trans_stmt ud_dists
          {transform_action= IgnoreTransform; dadlevel= AutoDiffable}
          body
        |> unwrap_block_or_skip in
      match
        List.find_opt annotations ~f:(fun (a : Annotation.t) ->
            a.name = "grad" && List.is_empty a.args)
      with
      | None ->
          [ Program.
              { fdrt= returntype
              ; fdname= funname.name
              ; fdsuffix= Fun_kind.(suffix_from_name funname.name)
              ; fdargs
              ; fdannotations= annotations
              ; fdbody= raw_body
              ; fdloc= ts.smeta.loc } ]
      | Some grad_ann ->
          let vg_name = fresh_grad_vg_name funname.name in
          let partial_samples =
            List.filter_map arguments ~f:(fun (ad, ut, (id : Ast.identifier)) ->
                if
                  UnsizedType.is_discrete_type ut
                  || UnsizedType.is_dataonlytype ad
                then None
                else
                  let sample =
                    Expr.
                      { pattern= Var id.name
                      ; meta=
                          Typed.Meta.create ~type_:ut ~adlevel:ad
                            ~loc:id.id_loc () } in
                  Some (ut, sample)) in
          let partials = List.map partial_samples ~f:fst in
          let tuple_ty = UnsizedType.UTuple (UReal :: partials) in
          let vg_body =
            Option.map raw_body ~f:(rewrite_grad_returns partial_samples) in
          let fn_suffix = Fun_kind.(suffix_from_name funname.name) in
          let vg_call_suffix =
            match fn_suffix with
            | Fun_kind.FnDist (support, _) ->
                Fun_kind.FnDist (support, Unnormalized)
            | s -> s in
          let vg_def =
            Program.
              { fdrt= ReturnType tuple_ty
              ; fdname= vg_name
              ; fdsuffix= fn_suffix
              ; fdargs
              ; fdannotations= []
              ; fdbody= vg_body
              ; fdloc= ts.smeta.loc } in
          let arg_exprs =
            List.map arguments ~f:(fun (ad, ut, (id : Ast.identifier)) ->
                Expr.
                  { pattern= Var id.name
                  ; meta=
                      Typed.Meta.create ~type_:ut ~adlevel:ad
                        ~loc:id.id_loc () }) in
          let call_ad =
            List.fold_left arg_exprs ~init:UnsizedType.DataOnly
              ~f:(fun acc (e : Expr.Typed.t) ->
                if e.meta.adlevel = UnsizedType.AutoDiffable then
                  UnsizedType.AutoDiffable
                else acc) in
          let tuple_ad =
            UnsizedType.TupleAD
              (List.map (UnsizedType.UReal :: partials) ~f:(fun _ -> call_ad)) in
          let call =
            Expr.
              { pattern= FunApp (UserDefined (vg_name, vg_call_suffix), arg_exprs)
              ; meta=
                  Typed.Meta.create ~type_:tuple_ty ~adlevel:tuple_ad
                    ~loc:grad_ann.loc () } in
          let value =
            Expr.
              { pattern= TupleProjection (call, 1)
              ; meta=
                  Typed.Meta.create ~type_:UReal ~adlevel:call_ad
                    ~loc:grad_ann.loc () } in
          let f_body =
            Some
              Stmt.
                { pattern=
                    Block [Stmt.{pattern= Return (Some value); meta= grad_ann.loc}]
                ; meta= grad_ann.loc } in
          let fdannotations =
            List.map annotations ~f:(fun (a : Annotation.t) ->
                if a.name = "grad" && List.is_empty a.args then
                  {a with args= [vg_name]}
                else a) in
          let f_def =
            Program.
              { fdrt= returntype
              ; fdname= funname.name
              ; fdsuffix= Fun_kind.(suffix_from_name funname.name)
              ; fdargs
              ; fdannotations
              ; fdbody= f_body
              ; fdloc= ts.smeta.loc } in
          [vg_def; f_def])
  | _ ->
      Common.ICE.internal_error
        "Found non-function definition statement in function block"
      [@coverage off]

let get_block block prog =
  match block with
  | Program.Parameters -> prog.Ast.parametersblock
  | TransformedParameters -> prog.transformedparametersblock
  | GeneratedQuantities -> prog.generatedquantitiesblock

let trans_block ud_dists declc block prog =
  let f stmt (accum1, accum2, accum3) =
    match stmt with
    | { Ast.stmt=
          VarDecl
            { decl_type= type_
            ; variables
            ; transformation
            ; annotations
            ; is_global= true }
      ; smeta } ->
        let outvars, sizes, stmts =
          List.split3
          @@ List.map
               ~f:(fun Ast.{identifier; initial_value} ->
                 let decl_id = identifier.Ast.name in
                 let transform = Transformation.map trans_expr transformation in
                 let size, type_ =
                   check_transformed_sizedtype declc.transform_action transform
                     identifier.name type_ in
                 let outvar =
                   ( decl_id
                   , smeta.Ast.loc
                   , Program.
                       { out_constrained_st= type_
                       ; out_unconstrained_st=
                           transform_sizedtype transform type_
                       ; out_block= block
                       ; out_annotations= annotations
                       ; out_trans= transform } ) in
                 let stmts =
                   create_decl_with_assign decl_id declc (Sized type_)
                     initial_value annotations transform smeta.loc in
                 (outvar, size, stmts))
               variables in
        ( outvars @ accum1
        , List.concat sizes @ accum2
        , List.concat stmts @ accum3 )
    | stmt -> (accum1, accum2, trans_stmt ud_dists declc stmt @ accum3) in
  Ast.get_stmts (get_block block prog) |> List.fold_right ~f ~init:([], [], [])

let stmt_contains_check stmt =
  let is_check = function
    | Fun_kind.CompilerInternal (Internal_fun.FnCheck _) -> true
    | _ -> false in
  Stmt.Helpers.contains_fn_kind is_check stmt

let migrate_checks_to_end_of_block stmts =
  let checks, not_checks = List.partition ~f:stmt_contains_check stmts in
  not_checks @ checks

let gather_declarations (b : Ast.typed_statement Ast.block option) =
  let data = Ast.get_stmts b in
  List.concat_map data ~f:(function
    | Ast.{stmt= VarDecl {decl_type= sizedtype; transformation; variables; _}; _}
      ->
        List.map
          ~f:(fun Ast.{identifier; _} ->
            ( SizedType.map trans_expr sizedtype
            , Transformation.map trans_expr transformation
            , identifier.name ))
          variables
    | _ -> [])

let trans_prog filename (p : Ast.typed_program) : Program.Typed.t =
  let {Ast.functionblock; datablock; transformeddatablock; modelblock; _} =
    Deprecation_analysis.remove_unneeded_forward_decls p in
  let map f list_op =
    Option.value_map ~default:[]
      ~f:(fun {Ast.stmts; _} -> List.concat_map ~f stmts)
      list_op in
  let grab_fundef_names_and_types = function
    | {Ast.stmt= Ast.FunDef {funname; arguments= (_, type_, _) :: _; _}; _} ->
        [(funname.name, type_)]
    | _ -> [] in
  let ud_dists = map grab_fundef_names_and_types functionblock in
  let is_string_helper (s : Ast.typed_statement) =
    match s.stmt with
    | Ast.FunDef {string_params= _ :: _; _} -> true
    | _ -> false in
  let helpers, functionblock =
    match functionblock with
    | None -> ([], None)
    | Some ({stmts; _} as fb) ->
        let helpers, others = List.partition ~f:is_string_helper stmts in
        (helpers, Some {fb with stmts= others}) in
  string_helpers :=
    List.fold_left helpers ~init:String.Map.empty ~f:(fun acc s ->
        match s.Ast.stmt with
        | Ast.FunDef {funname; arguments; string_params; body; _} ->
            String.Map.add acc ~key:funname.name
              ~data:{params= Ast.fun_params arguments string_params; body}
        | _ -> acc);
  inline_depth := 0;
  grad_vg_counts := String.Map.empty;
  let trans_stmt = trans_stmt ud_dists in
  let get_name_size (s : Ast.typed_statement) =
    match s.Ast.stmt with
    | Ast.VarDecl {decl_type= st; variables; transformation; _} ->
        List.map
          ~f:(fun Ast.{identifier; _} ->
            ( identifier.name
            , trans_sizedtype st
            , transformation
            , s.Ast.smeta.loc ))
          variables
    | _ -> [] in
  let input_vars =
    map get_name_size datablock
    |> List.map ~f:(fun (n, st, _, loc) -> (n, loc, st)) in
  let declc = {transform_action= IgnoreTransform; dadlevel= DataOnly} in
  let datab = map (trans_stmt {declc with transform_action= Check}) datablock in
  let _, _, param =
    trans_block ud_dists
      {transform_action= Constrain; dadlevel= AutoDiffable}
      Parameters p in
  (* Backends will add to transform_inits and unconstrain_array as needed *)
  let transform_inits = [] in
  let unconstrain_array = [] in
  let out_param, paramsizes, param_gq =
    trans_block ud_dists {declc with transform_action= Constrain} Parameters p
  in
  let _, _, txparam =
    trans_block ud_dists
      {transform_action= Check; dadlevel= AutoDiffable}
      TransformedParameters p in
  let out_tparam, tparamsizes, txparam_gq =
    trans_block ud_dists
      {declc with transform_action= Check}
      TransformedParameters p in
  let out_gq, gq_sizes, gq_stmts =
    trans_block ud_dists
      {declc with transform_action= Check}
      GeneratedQuantities p in
  let output_vars = out_param @ out_tparam @ out_gq in
  let prepare_data =
    datab
    @ (map
         (trans_stmt {declc with transform_action= Check})
         transformeddatablock
      |> migrate_checks_to_end_of_block)
    @ paramsizes @ tparamsizes @ gq_sizes in
  let modelb = map (trans_stmt {declc with dadlevel= AutoDiffable}) modelblock in
  let log_prob =
    param
    @ (txparam |> migrate_checks_to_end_of_block)
    @
    match modelb with
    | [] -> []
    | hd :: _ -> [{pattern= Block modelb; meta= hd.meta}] in
  let txparam_decls, txparam_checks, txparam_stmts =
    txparam_gq
    |> List.partition3_map ~f:(function
      | Stmt.{pattern= Decl _; _} as d -> `Fst d
      | s when stmt_contains_check s -> `Snd s
      | s -> `Trd s) in
  let compiler_if_return cond =
    Stmt.
      { pattern=
          IfElse (cond, {pattern= Return None; meta= Location_span.empty}, None)
      ; meta= Location_span.empty } in
  let iexpr pattern = Expr.{pattern; meta= Typed.Meta.empty} in
  let fnot e = FunApp (Operator PNot, [e]) |> iexpr in
  let tparam_early_return =
    let to_var fv = iexpr (Var (Flag_vars.to_string fv)) in
    let v1 = to_var EmitTransformedParameters in
    let v2 = to_var EmitGeneratedQuantities in
    [compiler_if_return (fnot (EOr (v1, v2) |> iexpr))] in
  let gq_early_return =
    [ compiler_if_return
        (fnot (Var (Flag_vars.to_string EmitGeneratedQuantities) |> iexpr)) ]
  in
  let generate_quantities =
    param_gq @ txparam_decls @ tparam_early_return @ txparam_stmts
    @ txparam_checks @ gq_early_return
    @ migrate_checks_to_end_of_block gq_stmts in
  { functions_block= map (trans_fun_def ud_dists) functionblock
  ; input_vars
  ; prepare_data
  ; log_prob
  ; reverse_mode_log_prob= []
  ; generate_quantities
  ; transform_inits
  ; unconstrain_array
  ; output_vars
  ; prog_name= !Typechecker.model_name
  ; prog_path= filename }
