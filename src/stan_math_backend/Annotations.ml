open Middle.Annotation

let recognized_annotation a args target =
  match (a, args) with
  | "extern", [] -> (
      match target with
      | Function {has_body= false; _} -> Ok ()
      | Function {has_body= true; _} ->
          Error
            (Some
               (fun ppf () ->
                 Fmt.pf ppf
                   "Annotation '%@%s' can only be applied to functions without \
                    a body."
                   a))
      | Variable {type_; _} ->
          Error
            (Some
               (fun ppf () ->
                 Fmt.pf ppf
                   "Annotation '%@%s' can only be applied to functions, but \
                    was applied here to type %a."
                   a Middle.UnsizedType.pp type_)))
  | "vjp", _ -> (
      (* the typechecker checks the argument; the C++ backend ignores the
         annotation and differentiates the function body as usual *)
      match target with
      | Function _ -> Ok ()
      | Variable {type_; _} ->
          Error
            (Some
               (fun ppf () ->
                 Fmt.pf ppf
                   "Annotation '%@%s' can only be applied to functions, but \
                    was applied here to type %a."
                   a Middle.UnsizedType.pp type_)))
  | "grad", _ -> (
      (* the typechecker checks the argument and writes the body, which the C++
         backend differentiates as usual *)
      match target with
      | Function _ -> Ok ()
      | Variable {type_; _} ->
          Error
            (Some
               (fun ppf () ->
                 Fmt.pf ppf
                   "Annotation '%@%s' can only be applied to functions, but \
                    was applied here to type %a."
                   a Middle.UnsizedType.pp type_)))
  | "latent", [] -> (
      match target with
      | Variable _ -> Ok ()
      | Function _ ->
          Error
            (Some
               (fun ppf () ->
                 Fmt.pf ppf
                   "Annotation '%@%s' can only be applied to variables."
                   a)))
  | _ -> Error None
