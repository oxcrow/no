open Core

let isWhite c = match c with ' ' | '\t' | '\n' -> true | _ -> false
let isDigit c = match c with '0' .. '9' -> true | _ -> false
let isAlpha c = match c with 'A' .. 'Z' | 'a' .. 'z' -> true | _ -> false
let isdel c = not (isAlpha c || isDigit c)

let rec nextCharIdx file charIdx c =
  let a = peekFile file charIdx in
  match a == c with true -> charIdx | _ -> nextCharIdx file (charIdx + 1) c
;;

let lexWord file charIdx =
  let a = peekFile file (charIdx + 0) in
  let b = peekFile file (charIdx + 1) in

  let tokenWidth =
    match a with
    | '\n' -> Some (Cst.Newline, 1)
    | ' ' -> Some (Cst.Space, 1)
    | '\t' -> Some (Cst.Tab, 1)
    (* *)
    | ';' -> (
        match b with
        | ';' ->
            let width = nextCharIdx file charIdx '\n' - charIdx in
            Some (Cst.Comment width, width)
        | _ -> Some (Cst.Semicolon, 1))
    | '(' -> Some (Cst.Lparen, 1)
    | ')' -> Some (Cst.Rparen, 1)
    | '[' -> Some (Cst.Lbrack, 1)
    | ']' -> Some (Cst.Rbrack, 1)
    | '{' -> Some (Cst.Lbrace, 1)
    | '}' -> Some (Cst.Rbrace, 1)
    (* *)
    | '+' -> (
        match b with
        | '+' -> Some (Cst.PlusPlus, 2)
        | _ -> Some (Cst.Plus, 1) (* *))
    | '-' -> (
        match b with
        | '-' -> Some (Cst.MinusMinus, 2)
        | _ -> Some (Cst.Minus, 1) (* *))
    | '*' -> Some (Cst.Star, 1)
    | '/' -> Some (Cst.Slash, 1)
    | _ -> None
  in

  let tokenWidth =
    match tokenWidth with
    | Some _ -> tokenWidth
    | _ -> begin
        let nameToken =
          match isAlpha a with
          | true ->
              let width =
                let rec aux file charIdx widthAcc =
                  let a = peekFile file charIdx in
                  match not (isAlpha a || isDigit a) with
                  | true -> widthAcc
                  | _ -> aux file (charIdx + 1) (widthAcc + 1)
                in
                aux file charIdx 0
              in
              Some (Cst.Name width, width)
          | _ -> None
        in

        let digitToken =
          match isDigit a with
          | true ->
              let width =
                let rec aux file charIdx widthAcc =
                  let a = peekFile file charIdx in
                  match not (isDigit a) with
                  | true -> widthAcc
                  | _ -> aux file (charIdx + 1) (widthAcc + 1)
                in
                aux file charIdx 0
              in
              Some (Cst.Int width, width)
          | _ -> None
        in

        match (nameToken, digitToken) with
        | Some _, None -> nameToken
        | None, Some _ -> digitToken
        | _ -> None
      end
  in

  let token, charIdx =
    match tokenWidth with
    | Some (_, w) -> (tokenWidth, charIdx + w)
    | None -> (None, charIdx)
  in

  (token, charIdx)
;;

let widthOfFile (_, len, _) charIdx = len - charIdx

(** Parse (lisp (like (code))) in file *)
let parseLisp file charIdx accNodes =
  let node =
    Cst.Yarn (Cst.Hide (Cst.Invalid (widthOfFile file charIdx)) :: accNodes)
  in
  (node, charIdx)
;;

(** Parse nodes in file *)
let rec parseNodes file charIdx accNodes =
  let token, _ = lexWord file charIdx in
  let nodes, charIdx =
    match token with
    | Some (Cst.Comment _, w) -> parseNodes file (charIdx + w) accNodes
    | Some (Cst.Newline, w) | Some (Cst.Space, w) | Some (Cst.Tab, w) ->
        (accNodes, charIdx + w)
    | Some (Cst.Lparen, w) ->
        let node, charIdx = parseLisp file charIdx [] in
        (node :: accNodes, charIdx)
    | Some (Cst.Name _, w) ->
        let node = Cst.Hide (Cst.Invalid (widthOfFile file charIdx)) in
        (node :: accNodes, widthOfFile file charIdx)
    | None -> todo src "parse-nodes::store-error"
    | _ -> todo src "parse-nodes"
  in
  (nodes, charIdx)
;;

let parseFile file =
  let nodes, charIdx = parseNodes file 0 [] in
  Cst.File (nodes, fst3 file, thd3 file)
;;
