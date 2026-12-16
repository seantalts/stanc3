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
  | "grad", _ -> (
      (* the typechecker checks the argument and writes the body, [return
         vg(...).1;], which the C++ backend differentiates as usual *)
      match ty with
      | Middle.UnsizedType.UFun _ -> `Fine
      | _ -> `WrongType)
  | "vectorize", _ -> (
      (* the typechecker checks that it has no arguments. A call with
         containers runs the function on each element; only stanli runs such
         calls (Typechecker.vectorized_calls) *)
      match ty with
      | Middle.UnsizedType.UFun _ -> `Fine
      | _ -> `WrongType)
  | "latent", [] -> (
      match ty with Middle.UnsizedType.UFun _ -> `WrongType | _ -> `Fine)
  | _ -> `Unknown
