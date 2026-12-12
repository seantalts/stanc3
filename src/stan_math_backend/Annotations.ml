let recognized_annotation a args ty =
  match (a, args) with
  | "extern", [] -> (
      match ty with Middle.UnsizedType.UFun _ -> `Fine | _ -> `WrongType)
  | "vjp", _ -> (
      (* the typechecker checks the argument; the C++ backend ignores the
         annotation and differentiates the function body as usual *)
      match ty with
      | Middle.UnsizedType.UFun _ -> `Fine
      | _ -> `WrongType)
  | "latent", [] -> (
      match ty with Middle.UnsizedType.UFun _ -> `WrongType | _ -> `Fine)
  | _ -> `Unknown
