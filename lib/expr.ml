type expr =
  | Num of int
  | Neg of expr
  | Add of expr * expr
  | Sub of expr * expr
  | Mul of expr * expr
  | Div of expr * expr

(* OCaml's own operators wrap around when the answer doesn't fit in an int, so
   each of these checks for that. *)

let too_big sum =
  failwith
    (Printf.sprintf "%s doesn't fit between %d and %d" sum min_int max_int)

let neg a = if a = min_int then too_big (Printf.sprintf "-(%d)" a) else -a

let add a b =
  let sum = a + b in
  (* Only two numbers of the same sign can overflow, and then the sign flips. *)
  if a < 0 = (b < 0) && sum < 0 <> (a < 0) then
    too_big (Printf.sprintf "%d + %d" a b)
  else sum

let sub a b =
  let difference = a - b in
  if a < 0 <> (b < 0) && difference < 0 <> (a < 0) then
    too_big (Printf.sprintf "%d - %d" a b)
  else difference

let mul a b =
  let product = a * b in
  (* min_int / -1 wraps around to min_int, so dividing back misses that one. *)
  if (a = -1 && b = min_int) || (a <> 0 && product / a <> b) then
    too_big (Printf.sprintf "%d * %d" a b)
  else product

let div a b =
  if a = min_int && b = -1 then too_big (Printf.sprintf "%d / %d" a b)
  else a / b

let rec eval e =
  match e with
  | Num n -> n
  | Neg e -> neg (eval e)
  | Add (e1, e2) -> add (eval e1) (eval e2)
  | Sub (e1, e2) -> sub (eval e1) (eval e2)
  | Mul (e1, e2) -> mul (eval e1) (eval e2)
  | Div (e1, e2) -> div (eval e1) (eval e2)
