open Std

type t =
  | FileSystemPaths of string list
  | InMemory of string String.Map.t
  | Resolver of (string -> string option)

(** Where and how to look for #include-d files *)
let include_provider : t ref = ref (FileSystemPaths [])

(** Per-compile memoization map for [Resolver] lookups. *)
let resolved_cache : string String.Map.t ref = ref String.Map.empty
let clear_resolved_cache () = resolved_cache := String.Map.empty
