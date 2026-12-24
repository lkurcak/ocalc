open Lexer

(* Each parse_* function takes the tokens that are left, and gives back the
   expression they start with and the tokens after it. *)

let expected what tokens =
  let found =
    match tokens with [] -> "the end" | token :: _ -> Lexer.show token
  in
  failwith (Printf.sprintf "Expected %s, found %s" what found)

let number digits =
  match int_of_string_opt digits with
  | Some n -> Expr.Num n
  | None -> Expr.too_big digits

let rec parse_add tokens =
  let rec loop (left, tokens) =
    match tokens with
    | PLUS :: rest ->
        let right, rest = parse_mul rest in
        loop (Expr.Add (left, right), rest)
    | MINUS :: rest ->
        let right, rest = parse_mul rest in
        loop (Expr.Sub (left, right), rest)
    | _ -> (left, tokens)
  in
  loop (parse_mul tokens)

and parse_mul tokens =
  let rec loop (left, tokens) =
    match tokens with
    | TIMES :: rest ->
        let right, rest = parse_unary rest in
        loop (Expr.Mul (left, right), rest)
    | DIV :: rest ->
        let right, rest = parse_unary rest in
        loop (Expr.Div (left, right), rest)
    | _ -> (left, tokens)
  in
  loop (parse_unary tokens)

and parse_unary tokens =
  match tokens with
  (* Read with its minus, as the smallest number doesn't fit without it. *)
  | MINUS :: INT digits :: rest -> (number ("-" ^ digits), rest)
  | MINUS :: rest ->
      let e, rest = parse_unary rest in
      (Expr.Neg e, rest)
  | _ -> parse_primary tokens

and parse_primary tokens =
  match tokens with
  | INT digits :: rest -> (number digits, rest)
  | LPAREN :: rest -> (
      match parse_add rest with
      | e, RPAREN :: rest -> (e, rest)
      | _, rest -> expected "an operator or )" rest)
  | _ -> expected "a number" tokens

let parse_expr str =
  match parse_add (Lexer.tokenize str) with
  | e, [] -> e
  | _, rest -> expected "an operator" rest
