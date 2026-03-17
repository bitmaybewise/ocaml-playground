(* Phantom types for AST stages *)

type parsed
type evaluated

type _ expr =
  | Int : int -> _ expr
  | Add : 'a expr * 'a expr -> 'a expr
  | Var : string -> parsed expr  (* Variables only in parsed stage *)
  | Value : int -> evaluated expr (* Resolved values only in evaluated stage *)

let rec eval : parsed expr -> (string -> int) -> evaluated expr = fun e env ->
  match e with
  | Int n -> Int n
  | Add (a, b) ->
    let Value x = eval a env in
    let Value y = eval b env in
    Value (x + y)
  | Var name -> Value (env name)

let rec to_int : evaluated expr -> int = function
  | Int n -> n
  | Value n -> n
  | Add (a, b) -> to_int a + to_int b

(* Example usage *)
let () =
  let parsed_ast : parsed expr = Add (Int 1, Add (Var "x", Int 2)) in
  let env = function "x" -> 10 | _ -> 0 in
  let evaluated_ast : evaluated expr = eval parsed_ast env in
  Printf.printf "Result: %d\n" (to_int evaluated_ast)
