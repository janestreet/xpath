open! Core

module Specifier = struct
  type t =
    | Default_namespace
    | Prefixed_namespace of string
    | Attribute of int
    | Element_child of int
  [@@deriving sexp_of, compare]

  include Comparable.Make_plain (struct
      type nonrec t = t [@@deriving sexp_of, compare]
    end)
end

(* The parents of the node in reverse order *)
type t = (Specifier.t * Node.t) list [@@deriving sexp_of]

let compare a b =
  let a = List.rev a in
  let b = List.rev b in
  List.compare (fun (a, _) (b, _) -> Specifier.compare a b) a b [@nontail]
;;

include Comparable.Make_plain (struct
    type nonrec t = t [@@deriving sexp_of, compare]
  end)
