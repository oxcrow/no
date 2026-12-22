open Core

let usage () =
  write "Usage: no <command> [global-options]* [command-arguments]*";
  write "";
  write "No: A language for the workers of the world.";
  write "";
  write "command:";
  (*         "123-123-123-123-123-123-123-123-123-1" *)
  write (fmt "    %scompile c%s <path/to/file>    Compile and build binary." ansiGreen ansiReset);
  write (fmt "    %shelp    h%s [command]         Display help message." ansiGreen ansiReset);
  write "";
  write (emph "(Believe in yourself, when no one else will)")
  [@@ocamlformat "disable"]

let usageCompile () =
  write "Usage: no compile [arguments]* -- <path/to/file>";
  write "";
  write "positional-arguments:";
  (*         "123-123-123-123-123-123-123-123-123-1" *)
  write (fmt "    %spath/to/file%s        The path to file we want to compile" ansiGreen ansiReset);
  write "";
  write "arguments:";
  write (fmt "    %s--emit-qbe%s          Emit QBE IR, then stop." ansiCyan ansiReset);
  [@@ocamlformat "disable"]

type args = { filepath : string; command : string }

(* Parse command line arguments *)
let what () : args =
  let command, filepath =
    match Array.length Sys.argv < 2 with
    (* In case of not enough arguments, crash out! *)
    | true ->
        usage ();
        exit 0
    (* In case we found enough arguments, parse them with care! *)
    | false -> (
        (* Extract the arguments by first discarding the executable binary path *)
        let args =
          Array.to_list (Array.sub Sys.argv 1 (Array.length Sys.argv - 1))
        in
        (* NOTE: The command that is expected to be run by the compiler toolchain
         * Such as, `no compile`, `no help`, `no clean`, `no test`, `no run`, etc.
         * While this may seem complex, it's necessary. lol. *)
        let cmd = List.hd args in
        match cmd with
        (* If help command is found, show usage, then exit normally *)
        | "help" | "h" -> (
            let forWhat = List.nth_opt args 1 in
            match forWhat with
            | None ->
                usage ();
                exit 0
            | Some cmd -> (
                match cmd with
                | "compile" | "c" ->
                    usageCompile ();
                    exit 0
                | _ ->
                    die src
                      [
                        damn "Unable to show help for unknown compiler command.";
                        "";
                        info @@ fmt "I don't know what '%s' command means." cmd;
                        info "So, I can not show any help for it.";
                        "";
                        hint "Run `$ no help` to see what commands exist.";
                        hint "Then try `$ no help <command>` for help.";
                      ]))
        (* If compile command is found search for the root file to compile *)
        | "compile" | "c" -> (
            let filePath =
              List.nth_opt
                (List.filter
                   (* An argument that does not start with - is our root file path.
                    * Multiple such arguments can exist (by mistake),
                    * thus only the first one is parsed. *)
                   (fun arg -> not (String.starts_with ~prefix:"-" arg))
                   (List.tl args))
                0
            in
            match filePath with
            | Some file ->
                if Filename.extension file <> ".no" then
                  die src
                    [
                      damn "Unable to compile file without .no extension.";
                      "";
                      info
                        "I can only compile code from files with .no extension.";
                      info "I expect the filepath to be given as,";
                      "";
                      info @@ info "$ no compile <path/to/file>.no ";
                      "";
                      hint "Give me the correct extension, please.";
                    ];
                (cmd, file)
            | None ->
                die src
                  [
                    damn "Unable to parse filename from arguments.";
                    "";
                    info "I can not compile if you do not give me a filepath.";
                    info "I expect the filepath to be given as,";
                    "";
                    info @@ info "$ no compile <path/to/file>.no";
                    "";
                    hint "Give me the correct filepath, please.";
                    hint "Don't forget the .no extension.";
                  ])
        (* If nothing is found, show usage, then crash out! *)
        | _ ->
            die src
              [
                damn "Unable to execute unknown compiler command.";
                "";
                info @@ fmt "I don't know what '%s' command means." cmd;
                info "So, I can not execute it.";
                "";
                hint "Run `$ no help` for help.";
              ])
  in
  { filepath; command }
;;

let driver () =
  let args : args = what () in
  let open Parse in
  (* Run the command that was parsed from command line arguments *)
  (match args.command with
  | "compile" | "c" ->
      let file = readFile args.filepath in
      let ast = parseFile file in
      unit
  | _ -> never src);
  unit
;;

let main () =
  try driver () with
  | Failure msg -> dump "%s\n" msg
  | exn ->
      dump "%s\n" (Printexc.to_string exn);
      exit 0
;;
