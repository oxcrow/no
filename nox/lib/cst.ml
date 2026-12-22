open Core

type file = File of nodes list * string * string
[@@deriving show { with_path = false }]

and nodes = Yarn of nodes list | Atom of tokens | Hide of tokens

and tokens =
  | Comment of width
  | Newline
  | Space
  | Tab
  (* *)
  | Semicolon
  | Lparen
  | Rparen
  | Lbrack
  | Rbrack
  | Lbrace
  | Rbrace
  (* *)
  | PlusPlus
  | MinusMinus
  | Plus
  | Minus
  | Star
  | Slash
  (* *)
  | Name of width
  | Int of width
  (* *)
  | Invalid of width

and width = int
