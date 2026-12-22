open Core

type file = { nodes : nodes list } [@@deriving show { with_path = false }]

and nodes =
  | Yarn of { nodes : nodes list; nodeId : int; loc : loc }
  | Atom of { value : atoms; nodeId : int; loc : loc }

and atoms =
  | Symbol of unit * unit * unit
  | Name of { nameId : int }
  | Int of unit
  | Unit

(* Location *)
and loc = (lox[@opaque])
and lox = Location of { charIdx : int; lineIdx : int; colIdx : int }
