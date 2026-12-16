(** Abstract syntax tree for Stan. Defined with the 'two-level types' pattern,
    where the variant types are not directly recursive, but rather parametric in
    some other type.

    This type ends up being substituted for the fixpoint of the recursive type
    itself including metadata. So instead of recursively referencing
    [expression] you would instead reference type parameter ['e], which will
    later be filled in with something like
    [type expr_with_meta = metadata expression] *)

open Std
open Std.Compare
open Std.Sexp_conv
open Middle

(** Our type for identifiers, on which we record a location *)
type identifier =
  {name: string; id_loc: (Location_span.t[@sexp.opaque] [@compare.ignore])}
[@@deriving sexp_of, compare]

(** Indices for array access *)
type 'e index =
  | All
  | Single of 'e
  | Upfrom of 'e
  | Downfrom of 'e
  | Between of 'e * 'e
[@@deriving sexp_of, compare, map, fold]

(** Front-end function kinds *)
type fun_kind = StanLib of Fun_kind.suffix | UserDefined of Fun_kind.suffix
[@@deriving compare, sexp_of]

(** Expression shapes (used for both typed and untyped expressions, where we
    substitute untyped_expression or typed_expression for 'e *)
type ('e, 'f, 'p) expression =
  | TernaryIf of 'e * 'e * 'e
  | BinOp of 'e * Operator.t * 'e
  | PrefixOp of Operator.t * 'e
  | PostfixOp of 'e * Operator.t
  | Variable of identifier
  | IntNumeral of string
  | RealNumeral of string
  | ImagNumeral of string
  | FunApp of 'f * identifier * 'e list
  | CondDistApp of 'f * identifier * 'e list
  | Promotion of 'e * 'p
  | GetTarget
  | ArrayExpr of 'e list
  | RowVectorExpr of 'e list
  | Paren of 'e
  | Indexed of 'e * 'e index list
  | TupleProjection of 'e * int
  | TupleExpr of 'e list
[@@deriving sexp_of, compare, map, fold]

type ('m, 'f, 'p) expr_with =
  {expr: (('m, 'f, 'p) expr_with, 'f, 'p) expression; emeta: 'm}
[@@deriving sexp_of, compare]

(** Untyped expressions, which have location_spans as meta-data *)
type located_meta = {loc: (Location_span.t[@sexp.opaque] [@compare.ignore])}
[@@deriving sexp_of, compare]

type untyped_expression = (located_meta, unit, Nothing.t) expr_with
[@@deriving sexp_of, compare]

(** Typed expressions also have meta-data after type checking: a location_span,
    as well as a type and an origin block (lub of the origin blocks of the
    identifiers in it) *)
type typed_expr_meta =
  { loc: (Location_span.t[@sexp.opaque])
  ; ad_level: UnsizedType.autodifftype
  ; type_: UnsizedType.t }
[@@deriving sexp_of]

type typed_expression =
  ( typed_expr_meta
  , fun_kind
  , UnsizedType.t * UnsizedType.autodifftype )
  expr_with
[@@deriving sexp_of]

let expr_loc_lub exprs =
  match List.map ~f:(fun e -> e.emeta.loc) exprs with
  | [] -> Location_span.empty
  | [hd] -> hd
  | x1 :: tl -> List.fold_left ~init:x1 ~f:Location_span.merge tl

(** Least upper bound of expression autodiff types *)
let expr_ad_lub exprs =
  exprs |> List.map ~f:(fun x -> x.emeta.ad_level) |> UnsizedType.lub_ad_type

(** Assignment operators *)
type assignmentoperator = Assign | OperatorAssign of Operator.t
[@@deriving sexp_of, compare]

(** Truncations *)
type 'e truncation =
  | NoTruncate
  | TruncateUpFrom of 'e
  | TruncateDownFrom of 'e
  | TruncateBetween of 'e * 'e
[@@deriving sexp_of, compare, map, fold]

(** Things that can be printed. [PStringParam] is a use of a [string] parameter
    of a [--stdlib] check helper; the parser produces it, and [Ast_to_Mir]
    replaces it with the literal at each inlined call, so it never reaches the
    MIR. *)
type 'e printable =
  | PString of string
  | PExpr of 'e
  | PStringParam of identifier
[@@deriving sexp_of, compare, map, fold]

type ('l, 'e) lvalue =
  | LVariable of identifier
  | LIndexed of 'l * 'e index list
  | LTupleProjection of 'l * int
[@@deriving sexp_of, compare, map, fold]

type 'l lvalue_pack =
  | LValue of 'l
  | LTuplePack of
      { lvals: 'l lvalue_pack list
      ; loc: (Location_span.t[@sexp.opaque] [@compare.ignore]) }
[@@deriving sexp_of, compare, map, fold]

type ('e, 'm) lval_with = {lval: (('e, 'm) lval_with, 'e) lvalue; lmeta: 'm}
[@@deriving sexp_of, compare, map, fold]

type untyped_lval = (untyped_expression, located_meta) lval_with
[@@deriving sexp_of, compare, map, fold]

type untyped_lval_pack = untyped_lval lvalue_pack [@@deriving sexp_of, compare]

type typed_lval = (typed_expression, typed_expr_meta) lval_with
[@@deriving sexp_of, map, fold]

type typed_lval_pack = typed_lval lvalue_pack [@@deriving sexp_of]

type 'e variable = {identifier: identifier; initial_value: 'e option}
[@@deriving sexp_of, compare, map, fold]

(** Statement shapes, where we substitute untyped_expression and
    untyped_statement for 'e and 's respectively to get untyped_statement and
    typed_expression and typed_statement to get typed_statement *)
type ('e, 's, 'l, 'f) statement =
  | Assignment of
      {assign_lhs: 'l lvalue_pack; assign_op: assignmentoperator; assign_rhs: 'e}
  | NRFunApp of 'f * identifier * 'e list
  | StrFunApp of
      'f
      * identifier
      * 'e printable list
      * (Location_span.t list[@sexp.opaque] [@compare.ignore])
      (** A call statement with at least one string argument, which is only
          valid for a [--stdlib] check helper with [string] parameters. The list
          holds the location of each argument, for error messages. *)
  | TargetPE of 'e
  | JacobianPE of 'e
  | Tilde of
      { arg: 'e
      ; distribution: identifier
      ; kind: 'f
      ; args: 'e list
      ; truncation: 'e truncation }
  | Break
  | Continue
  | Return of 'e
  | ReturnVoid
  | Print of 'e printable list
  | Reject of 'e printable list
  | FatalError of 'e printable list
  | Skip
  | IfThenElse of 'e * 's * 's option
  | While of 'e * 's
  | For of
      { loop_variable: identifier
      ; lower_bound: 'e
      ; upper_bound: 'e
      ; loop_body: 's }
  | ForEach of identifier * 'e * 's
  | Profile of string * 's list
  | Block of 's list
  | VarDecl of
      { decl_type: 'e SizedType.t
      ; transformation: 'e Transformation.t
      ; is_global: bool
      ; annotations: Annotation.t list
      ; variables: 'e variable list }
  | FunDef of
      { returntype: UnsizedType.returntype
      ; funname: identifier
      ; arguments:
          (Middle.UnsizedType.autodifftype * Middle.UnsizedType.t * identifier)
          list
      ; string_params: (int * identifier) list [@sexp_drop_if List.is_empty]
            (** [string] parameters of a [--stdlib] check helper, with their
                0-based positions in the full parameter list. They are kept
                apart from [arguments] so that no [string] type is needed in
                [UnsizedType]. *)
      ; annotations: Annotation.t list
      ; body: 's }
[@@deriving sexp_of, compare, map, fold]

type statement_type =
  {controlflow: completeness; breaks: Location_span.t list; continues: bool}

and completeness = Incomplete of incomplete | Complete of complete

and incomplete =
  | Next
  | LoopBreaks of Location_span.t list
  | EmptyRange of Location_span.t
  | EmptyContainer of Location_span.t

and complete =
  | CWhile of Location_span.t
  | CIfElse of complete * complete
  | CContinue of Location_span.t
  | CBreak of Location_span.t
  | CReturn of Location_span.t
  | CReject of Location_span.t
  | CFatalError of Location_span.t
[@@deriving sexp_of]

type ('e, 'm, 'l, 'f) statement_with =
  {stmt: ('e, ('e, 'm, 'l, 'f) statement_with, 'l, 'f) statement; smeta: 'm}
[@@deriving sexp_of, compare]

(** Untyped statements, which have location_spans as meta-data *)
type untyped_statement =
  (untyped_expression, located_meta, untyped_lval, unit) statement_with
[@@deriving sexp_of, compare]

let mk_untyped_statement ~stmt ~loc : untyped_statement = {stmt; smeta= {loc}}

type stmt_typed_located_meta =
  {loc: (Middle.Location_span.t[@sexp.opaque]); flow_type: statement_type}
[@@deriving sexp_of]

(** Typed statements also have meta-data after type checking: a location_span,
    as well as a statement returntype to check that function bodies have the
    right return type *)
type typed_statement =
  ( typed_expression
  , stmt_typed_located_meta
  , typed_lval
  , fun_kind )
  statement_with
[@@deriving sexp_of]

let mk_typed_statement ~stmt ~loc ~flow_type = {stmt; smeta= {loc; flow_type}}

(** Program shapes, where we obtain types of programs if we substitute typed or
    untyped statements for 's *)
type 's block =
  {stmts: 's list; xloc: (Location_span.t[@sexp.opaque] [@compare.ignore])}
[@@deriving sexp_of, compare, map, fold]

type comment_type =
  | LineComment of string * Location_span.t
  | Include of string * Location_span.t
  | BlockComment of string list * Location_span.t
  | Separator of Location.t
      (** Separator records the location of items like commas, operators, and
          keywords which don't have location information stored in the AST but
          are useful for placing comments in pretty printing *)

type 's program =
  { functionblock: 's block option
  ; datablock: 's block option
  ; transformeddatablock: 's block option
  ; parametersblock: 's block option
  ; transformedparametersblock: 's block option
  ; modelblock: 's block option
  ; generatedquantitiesblock: 's block option
  ; comments: (comment_type list[@sexp.opaque] [@compare.ignore]) }
[@@deriving sexp_of, compare, map, fold]

let get_stmts b = Option.value_map ~default:[] ~f:(fun x -> x.stmts) b

(** Untyped programs (before type checking) *)
type untyped_program = untyped_statement program [@@deriving sexp_of, compare]

(** Typed programs (after type checking) *)
type typed_program = typed_statement program [@@deriving sexp_of]

(*========================== Helper functions ===============================*)

(** Forgetful function from typed to untyped expressions *)
let rec untyped_expression_of_typed_expression
    ({expr; emeta} : typed_expression) : untyped_expression =
  match expr with
  | Promotion (e, _) -> untyped_expression_of_typed_expression e
  | _ ->
      { expr=
          map_expression untyped_expression_of_typed_expression ignore
            (fun _ ->
              (Common.ICE.internal_error "Promotion snuck through!"
               [@coverage off]))
            expr
      ; emeta= {loc= emeta.loc} }

let rec untyped_lvalue_of_typed_lvalue ({lval; lmeta} : typed_lval) :
    untyped_lval =
  { lval=
      map_lvalue untyped_lvalue_of_typed_lvalue
        untyped_expression_of_typed_expression lval
  ; lmeta= {loc= lmeta.loc} }

let rec untyped_lvalue_of_typed_lvalue_pack :
    typed_lval lvalue_pack -> untyped_lval lvalue_pack = function
  | LValue lv -> LValue (untyped_lvalue_of_typed_lvalue lv)
  | LTuplePack {lvals; loc} ->
      LTuplePack
        {lvals= List.map ~f:untyped_lvalue_of_typed_lvalue_pack lvals; loc}

(** Forgetful function from typed to untyped statements *)
let rec untyped_statement_of_typed_statement {stmt; smeta} =
  match stmt with
  | IfThenElse (_, _, Some _) ->
      (* An else-if chain nests each IfThenElse in the else branch of the one
         before it. Walk down it with a loop and rebuild it from the last branch
         up, so that a long chain needs no more stack than one if-else. *)
      let rec descend ({stmt; smeta} : typed_statement) outer =
        match stmt with
        | IfThenElse (cond, ifb, Some next) ->
            descend next ((cond, ifb, smeta.loc) :: outer)
        | _ ->
            ( { stmt=
                  map_statement untyped_expression_of_typed_expression
                    untyped_statement_of_typed_statement
                    untyped_lvalue_of_typed_lvalue
                    (fun _ -> ())
                    stmt
              ; smeta= {loc= smeta.loc} }
            , outer ) in
      let last, outer = descend {stmt; smeta} [] in
      List.fold_left outer ~init:last ~f:(fun elseb (cond, ifb, loc) ->
          let ifb = untyped_statement_of_typed_statement ifb in
          { stmt=
              IfThenElse
                (untyped_expression_of_typed_expression cond, ifb, Some elseb)
          ; smeta= {loc} })
  | _ ->
      { stmt=
          map_statement untyped_expression_of_typed_expression
            untyped_statement_of_typed_statement untyped_lvalue_of_typed_lvalue
            (fun _ -> ())
            stmt
      ; smeta= {loc= smeta.loc} }

(** Forgetful function from typed to untyped programs *)
let untyped_program_of_typed_program : typed_program -> untyped_program =
  map_program untyped_statement_of_typed_statement

(** in practice, we never want to fold over the FnKind or Promotion types so we
    shadow the [@@derived] fold_expression *)

let fold_expression f acc e = fold_expression f Fun.const Fun.const acc e
let fold_lval_with f acc lval = fold_lval_with f Fun.const acc lval
let fold_statement f g h acc s = fold_statement f g h Fun.const acc s

(** similarly for map *)

let map_expression f e = map_expression f Fun.id Fun.id e
let map_lval_with f lval = map_lval_with f Fun.id lval
let map_statement f g h s = map_statement f g h Fun.id s

(** [compare_untyped_program a b = 0], found from a worklist of statement pairs
    rather than by recursion, since an else-if chain nests one statement per
    branch. Each pair is compared as [compare_untyped_statement] does, except
    for its substatements, which join the worklist. *)
let equal_untyped_program (a : untyped_program) (b : untyped_program) =
  let ignore_statements _ _ = 0 in
  let statements p =
    let found = ref [] in
    ignore
      (map_program
         (fun s ->
           found := s :: !found;
           s)
         p);
    !found in
  let substatements (s : untyped_statement) =
    fold_statement
      (fun acc _ -> acc)
      (fun acc s -> s :: acc)
      (fun acc _ -> acc)
      [] s.stmt in
  let rec equal_pairs = function
    | [] -> true
    | ((x : untyped_statement), (y : untyped_statement)) :: rest ->
        compare_statement compare_untyped_expression ignore_statements
          compare_untyped_lval
          (fun () () -> 0)
          x.stmt y.stmt
        = 0
        && compare_located_meta x.smeta y.smeta = 0
        (* Equal shapes have as many substatements. *)
        && equal_pairs
             (List.rev_append
                (List.combine (substatements x) (substatements y))
                rest) in
  compare_program ignore_statements a b = 0
  && equal_pairs (List.combine (statements a) (statements b))

let mk_typed_expression ~expr ~loc ~type_ ~ad_level =
  {expr; emeta= {loc; type_; ad_level}}

let rec expr_of_lvalue {lval; lmeta} =
  { expr=
      (match lval with
      | LVariable s -> Variable s
      | LIndexed (l, i) -> Indexed (expr_of_lvalue l, i)
      | LTupleProjection (l, i) -> TupleProjection (expr_of_lvalue l, i))
  ; emeta= lmeta }

let exprs_in_index = function
  | All -> []
  | Single e -> [e]
  | Upfrom e -> [e]
  | Downfrom e -> [e]
  | Between (e1, e2) -> [e1; e2]

let rec extract_ids {expr; _} =
  match expr with
  | Variable id -> [id]
  | Promotion (e, _)
   |Paren e
   |TupleProjection (e, _)
   |PrefixOp (_, e)
   |PostfixOp (e, _) ->
      extract_ids e
  | TernaryIf (e1, e2, e3) ->
      List.concat [extract_ids e1; extract_ids e2; extract_ids e3]
  | BinOp (e1, _, e2) -> extract_ids e1 @ extract_ids e2
  | ArrayExpr es
   |RowVectorExpr es
   |TupleExpr es
   |CondDistApp (_, _, es)
   |FunApp (_, _, es) ->
      List.concat_map ~f:extract_ids es
  | Indexed (lv, ind) ->
      List.concat_map ~f:extract_ids
        (lv :: List.concat_map ~f:exprs_in_index ind)
  | IntNumeral _ | RealNumeral _ | ImagNumeral _ | GetTarget -> []

let rec lvalue_of_expr_opt ({expr; emeta} : untyped_expression) =
  let open Option.Syntax in
  let rec base_lvalue {expr; emeta} =
    let+ lval =
      match expr with
      | Variable s -> Some (LVariable s)
      | Indexed (l, i) ->
          let+ lv = base_lvalue l in
          LIndexed (lv, i)
      | TupleProjection (l, i) ->
          let+ lv = base_lvalue l in
          LTupleProjection (lv, i)
      | _ -> None in
    {lval; lmeta= emeta} in
  match expr with
  | TupleExpr l ->
      let+ lvals = List.map ~f:lvalue_of_expr_opt l |> Option.all in
      LTuplePack {lvals; loc= emeta.loc}
  | _ ->
      let+ l = base_lvalue {expr; emeta} in
      LValue l

(** Rewrite the uses of a [--stdlib] check helper's [string] parameters [names]
    in its [body]. A parameter passed to [print], [reject] or [fatal_error]
    becomes a [PStringParam], and a call statement that passes one becomes a
    [StrFunApp]. Any other use stays a [Variable], which the typechecker
    rejects. *)
let resolve_string_params names (body : untyped_statement) =
  let to_printable (e : untyped_expression) =
    match e.expr with
    | Variable id when String.Set.mem id.name names -> PStringParam id
    | _ -> PExpr e in
  let printables = List.map ~f:(function PExpr e -> to_printable e | p -> p) in
  let rec go ({stmt; smeta} : untyped_statement) =
    let stmt =
      match stmt with
      | Print ps -> Print (printables ps)
      | Reject ps -> Reject (printables ps)
      | FatalError ps -> FatalError (printables ps)
      | StrFunApp (k, id, ps, locs) -> StrFunApp (k, id, printables ps, locs)
      | NRFunApp (k, id, es) ->
          let ps = List.map ~f:to_printable es in
          if List.exists ps ~f:(function PStringParam _ -> true | _ -> false)
          then
            StrFunApp
              ( k
              , id
              , ps
              , List.map es ~f:(fun (e : untyped_expression) -> e.emeta.loc) )
          else stmt
      | _ -> map_statement Fun.id go Fun.id stmt in
    {stmt; smeta} in
  if String.Set.is_empty names then body else go body

(** All parameters of a function definition in order: the typed [arguments] with
    the [string_params] put back at their positions *)
let fun_params arguments string_params =
  let rec merge i args strs =
    match (args, strs) with
    | _, (j, sid) :: strs when i = j -> `Str sid :: merge (i + 1) args strs
    | arg :: args, _ -> `Arg arg :: merge (i + 1) args strs
    | [], _ -> List.map ~f:(fun (_, sid) -> `Str sid) strs in
  merge 0 arguments string_params

let type_of_arguments (l : (UnsizedType.autodifftype * UnsizedType.t * 'a) list)
    : UnsizedType.argumentlist =
  List.map ~f:(fun (a, t, _) -> (a, t)) l

(* XXX: the parser produces inaccurate locations: smeta.loc.begin_loc is the
   last token before the current statement and all the whitespace between two
   statements appears as if it were part of the second statement. get_first_loc
   tries to skip the leading whitespace and approximate the location of the
   first token in the statement.

   TODO: See if $sloc works better than $loc for this *)

let get_loc_dt (t : untyped_expression SizedType.t) =
  match t with
  | SInt | SReal | SComplex | STuple _ -> None
  | SVector (_, e)
   |SRowVector (_, e)
   |SMatrix (_, e, _)
   |SComplexVector e
   |SComplexRowVector e
   |SComplexMatrix (e, _)
   |SArray (_, e) ->
      Some e.emeta.loc.begin_loc

let get_loc_tf (t : untyped_expression Transformation.t) =
  match t with
  | Lower e
   |Upper e
   |LowerUpper (e, _)
   |Offset e
   |Multiplier e
   |OffsetMultiplier (e, _) ->
      Some e.emeta.loc.begin_loc
  | _ -> None

let get_first_loc (s : untyped_statement) =
  match s.stmt with
  | NRFunApp (_, id, _)
   |StrFunApp (_, id, _, _)
   |For {loop_variable= id; _}
   |ForEach (id, _, _)
   |FunDef {funname= id; _} ->
      id.id_loc.begin_loc
  | TargetPE e | JacobianPE e | Return e | IfThenElse (e, _, _) | While (e, _)
    ->
      e.emeta.loc.begin_loc
  | Assignment _ | Profile _ | Block _ | Tilde _ | Break | Continue
   |ReturnVoid | Print _ | Reject _ | FatalError _ | Skip ->
      s.smeta.loc.begin_loc
  | VarDecl {decl_type; transformation; variables; _} -> (
      match get_loc_dt decl_type with
      | Some loc -> loc
      | None -> (
          match get_loc_tf transformation with
          | Some loc -> loc
          | None -> (List.hd_exn variables).identifier.id_loc.begin_loc))
