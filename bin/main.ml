open Ocalc

let fail msg =
  Printf.eprintf "Error: %s\n" msg;
  exit 1

(* Flushed each time. Left to the end, a failure to write would be ignored by
   OCaml, and an error on stderr would come before the answers it follows. *)
let write text =
  try
    print_string text;
    flush stdout
  with Sys_error why -> fail ("Can't write to stdout: " ^ why)

let calculate_and_print input =
  match Expr.eval (Parser.parse_expr input) with
  | result -> write (Printf.sprintf "%d\n" result)
  | exception Failure msg -> fail msg
  | exception Division_by_zero -> fail "Division by zero"

let () =
  let args = Array.to_list Sys.argv in
  match List.tl args with
  | [] -> (
      (* No arguments: read from stdin interactively *)
      write "Enter expression: ";
      match read_line () with
      | input -> calculate_and_print input
      | exception End_of_file -> ()
      | exception Sys_error why -> fail ("Can't read stdin: " ^ why))
  | expressions ->
      (* Arguments provided: evaluate each one *)
      List.iter calculate_and_print expressions
