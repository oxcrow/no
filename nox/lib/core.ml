(* Current position within our code, useful to track bugs. *)
external src : string * int * int * int = "%loc_POS"

(* Tuple type to represent the source code position. *)
type tsrc = string * int * int * int

(* Error report data. *)
type 'a uerror = { message : string; source : usrc; error : (int * any) option }
and usrc = { file : string; line : int; start : int; end' : int }
and any = Any : 'a -> any

exception Report of any uerror

(* Create source record from source tuple. *)
let source (source : tsrc) : usrc =
  let file, line, start, end' = source in
  { file; line; start; end' }
;;

(* Extract filename from location. *)
let fileOfSource (source : usrc) : string = source.file

(* Extract line number from location. *)
let lineOfSource (source : usrc) : int = source.line

(* Common useful commands *)
let write = print_endline
let dump = Printf.eprintf
let fmt = Printf.sprintf
let unit = ()

(* ANSI terminal characters *)
let ansiItalic = "\x1b[3m"
let ansiReset = "\x1b[0m"
let ansiRed = "\x1b[31m"
let ansiGreen = "\x1b[32m"
let ansiCyan = "\x1b[36m"

(* Unicoded characters *)
let whyChar = "●" (* U+25CF *)
let tipChar = "○" (* U+25C7 *)
let bendChar = "╰" (* U+2570 *)
let dashChar = "─" (* U+2500 *)
let sideChar = "│" (* U+2502 *)
let spaceChar = " "
let caretChar = "\n"
let tabChar = "    "

(* Message line formatters *)
let damn s = ansiRed ^ " <> " ^ ansiReset ^ s ^ ansiReset
let bend s = spaceChar ^ bendChar ^ dashChar ^ spaceChar ^ s
let info s = tabChar ^ s
let emph s = ansiItalic ^ s ^ ansiReset
let hint s = tabChar ^ ansiGreen ^ "Hint:" ^ ansiReset ^ spaceChar ^ s
let quote s = "'" ^ s ^ "'"

(* Extract data from tuples *)
let fst3 (x, _, _) = x
let snd3 (_, x, _) = x
let thd3 (_, _, x) = x

(** Print error message and kill process *)
let die (src : tsrc) (msg : string list) =
  let source = source src in
  let head = String.concat "\n" msg in
  let foot =
    String.concat "\n"
      [
        fmt "(%sError emitted from compiler source: %s:%d%s)" ansiItalic
          (fileOfSource source) (lineOfSource source) ansiReset;
        fmt "(%sBelieve in yourself, when no one else will%s)" ansiItalic
          ansiReset;
      ]
  in
  failwith (head ^ caretChar ^ caretChar ^ foot)
;;

let todo (src : tsrc) message =
  let source = source src in
  let head =
    let cap = String.uppercase_ascii in
    String.concat "\n"
      [
        damn "My devs promised me that a section of code was not implemented.";
        info "They seem to be morons, because somehow it executed.";
        "";
        info @@ info @@ fmt "> %s" (cap message);
        "";
        hint "This is not your fault, dear user.";
        hint "My devs messed up. Sorry.";
      ]
  in
  let foot =
    String.concat "\n"
      [
        fmt "(%sError emitted from compiler source: %s:%d%s)" ansiItalic
          (fileOfSource source) (lineOfSource source) ansiReset;
        fmt "(%sBelieve in yourself, when no one else will%s)" ansiItalic
          ansiReset;
      ]
  in
  failwith (head ^ caretChar ^ caretChar ^ foot)
;;

let never (src : tsrc) =
  let source = source src in
  let head =
    String.concat "\n"
      [
        damn "Unreachable code executed.";
        "";
        info "My devs promised me that a section of code was unreachable.";
        info "They seem to be morons, because somehow it executed.";
        "";
        info
        @@ fmt "%sI seem to have an Internal Compiler Error.%s" ansiRed
             ansiReset;
        "";
        hint "This is not your fault, dear user.";
        hint "My devs messed up. Sorry.";
      ]
  in
  let foot =
    String.concat "\n"
      [
        fmt "(%sError emitted from compiler source: %s:%d%s)" ansiItalic
          (fileOfSource source) (lineOfSource source) ansiReset;
        fmt "(%sBelieve in yourself, when no one else will%s)" ansiItalic
          ansiReset;
      ]
  in
  failwith (head ^ caretChar ^ caretChar ^ foot)
;;

(* Assure that a condition is met, else execute a lambda, to do what the user wants. *)
let assure (source : tsrc) (condition : bool) f = if condition then () else f ()

(* Extract data from Option if it is Some, or raise error.
 * Use as, `data |> some source` *)
let some (source : tsrc) (value : 'a option) : 'a =
  match value with
  | Some x -> x
  | None -> failwith "Unable to unwrap Option value. (Since it is None)"
;;

(* Extract value from option; or else return a default value *)
let someOrElse (value : 'a option) (default : 'a) : 'a =
  match value with Some x -> x | None -> default
;;

(* Extract data from Option if it is Some, or raise error, using custom reporter.
 * Use as, `data |> maybe source (fun _ -> (* code *))` *)
let maybe (source : tsrc) (value : 'a option) f : 'a =
  match value with Some x -> x | None -> f ()
;;

(** Open a file and read its contents as string *)
let readFile (path : string) : string * int * string =
  let file = open_in_bin path in
  let len = in_channel_length file in

  let text = really_input_string file len in
  close_in file;

  (text, len, path)
;;

(** Read from file text *)
let peekFile (buf, len, _) charIdx =
  match charIdx < len with
  | true -> String.unsafe_get buf charIdx
  | false -> '\000'
;;

let isPeekEof (buf, len, _) charIdx =
  match charIdx < len with true -> false | false -> true
;;

(** Open a file using mmap and read its contents *)
let mapFile (path : string) =
  let file = Unix.openfile path [ Unix.O_RDONLY ] 0 in

  let buf =
    let size = (Unix.fstat file).Unix.st_size in
    (* If file is empty, handle it carefully *)
    match size with
    | 0 -> Bigarray.Array1.create Bigarray.char Bigarray.c_layout 0
    (* If file has text, mmap it from file *)
    | _ ->
        let bytes =
          Unix.map_file file Bigarray.char Bigarray.c_layout false [| -1 |]
        in
        let buf = Bigarray.array1_of_genarray bytes in
        buf
  in
  Unix.close file;

  (buf, Bigarray.Array1.dim buf, path)
;;

(** Read from mmap'd file buffer *)
let seekFile (buf, len, _) charIdx =
  match charIdx < len with
  | true -> Bigarray.Array1.unsafe_get buf charIdx
  | false -> '\000'
;;
