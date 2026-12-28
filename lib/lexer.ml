(* An INT is its digits, as they were written: whether they fit in an int can
   depend on the minus before them. *)
type token = INT of string | PLUS | MINUS | TIMES | DIV | LPAREN | RPAREN

let show token =
  match token with
  | INT digits -> digits
  | PLUS -> "+"
  | MINUS -> "-"
  | TIMES -> "*"
  | DIV -> "/"
  | LPAREN -> "("
  | RPAREN -> ")"

(* The character that starts at i, whole: in UTF-8, one can take several bytes.
   A byte that isn't text, or a control character, which wouldn't show, is
   given by its number. *)
let char_at str i =
  let char = String.get_utf_8_uchar str i in
  let c = str.[i] in
  if Uchar.utf_decode_is_valid char && c >= ' ' then
    String.sub str i (Uchar.utf_decode_length char)
  else Printf.sprintf "\\x%02x" (Char.code c)

let tokenize str =
  let len = String.length str in
  let rec loop i acc =
    if i >= len then List.rev acc
    else
      let c = str.[i] in
      match c with
      | ' ' -> loop (i + 1) acc (* skip whitespace *)
      | '+' -> loop (i + 1) (PLUS :: acc)
      | '-' -> loop (i + 1) (MINUS :: acc)
      | '*' -> loop (i + 1) (TIMES :: acc)
      | '/' -> loop (i + 1) (DIV :: acc)
      | '(' -> loop (i + 1) (LPAREN :: acc)
      | ')' -> loop (i + 1) (RPAREN :: acc)
      | '0' .. '9' ->
          (* read full number *)
          let j = ref (i + 1) in
          while !j < len && str.[!j] >= '0' && str.[!j] <= '9' do
            incr j
          done;
          loop !j (INT (String.sub str i (!j - i)) :: acc)
      | _ -> failwith ("Unknown char: " ^ char_at str i)
  in
  loop 0 []
