exception ParseError of string
exception EvalError of string

type value =
  | Int of int
  | Bool of bool

let value_to_string v =
  match v with
  | Int x -> Printf.sprintf "%d" x
  | Bool b -> Printf.sprintf "%b" b

type unop =
  | Neg
  | Not

let unop_of_token token =
  match token with
  | Token.Minus -> Some Neg
  | Token.Bang -> Some Not
  | _ -> None

type binop =
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | And
  | Or
  | Xor
  | Eq
  | Less
  | LessEq
  | Great
  | GreatEq

let binop_of_token token =
  match token with
  | Token.Plus -> Some Add
  | Token.Minus -> Some Sub
  | Token.Star -> Some Mul
  | Token.Slash -> Some Div
  | Token.Percent -> Some Mod
  | Token.And -> Some And
  | Token.Or -> Some Or
  | Token.Xor -> Some Xor
  | Token.Eq -> Some Eq
  | Token.Less -> Some Less
  | Token.LessEq -> Some LessEq
  | Token.Great -> Some Great
  | Token.GreatEq -> Some GreatEq
  | _ -> None

type expr =
  | Value of value
  | Unop of unop * expr
  | Binop of binop * expr * expr
  | Var of string
  | Let of string * expr * expr
  | If of expr * expr * expr

let rec to_string expr =
  match expr with
  | Value v -> value_to_string v
  | Unop (op, e) ->
    (match op, e with
    | Neg, Value (Int _) -> Printf.sprintf "-%s" (to_string e)
    | Not, Value (Bool _) -> Printf.sprintf "!%s" (to_string e)
    | _, _ -> "unexpected unary operation"
    )
  | Binop (op, e1, e2) ->
    (match op, e1, e2 with
    | Add, Value (Int _), Value (Int _) -> Printf.sprintf "%s+%s" (to_string e1) (to_string e2)
    | Sub, Value (Int _), Value (Int _) -> Printf.sprintf "%s-%s" (to_string e1) (to_string e2)
    | Mul, Value (Int _), Value (Int _) -> Printf.sprintf "%s*%s" (to_string e1) (to_string e2)
    | Div, Value (Int _), Value (Int _) -> Printf.sprintf "%s/%s" (to_string e1) (to_string e2)
    | And, Value (Bool _), Value (Bool _) -> Printf.sprintf "%s and %s" (to_string e1) (to_string e2)
    | Or, Value (Bool _), Value (Bool _) -> Printf.sprintf "%s or %s" (to_string e1) (to_string e2)
    | Xor, Value (Bool _), Value (Bool _) -> Printf.sprintf "%s xor %s" (to_string e1) (to_string e2)
    | Eq, Value _, Value _ -> Printf.sprintf "%s = %s" (to_string e1) (to_string e2)
    | Less, Value (Int _), Value (Int _) -> Printf.sprintf "%s < %s" (to_string e1) (to_string e2)
    | LessEq, Value (Int _), Value (Int _) -> Printf.sprintf "%s <= %s" (to_string e1) (to_string e2)
    | Great, Value (Int _), Value (Int _) -> Printf.sprintf "%s > %s" (to_string e1) (to_string e2)
    | GreatEq, Value (Int _), Value (Int _) -> Printf.sprintf "%s >= %s" (to_string e1) (to_string e2)
    | _ -> "unexpected binary operation"
    )
  | Var name -> Printf.sprintf "%s " name
  | Let (s, e1, e2) -> Printf.sprintf "let %s = %s in %s" s (to_string e1) (to_string e2)
  | If (c, e1, e2) -> Printf.sprintf "if %s then %s else %s" (to_string c) (to_string e1) (to_string e2)

let prefix_bp op =
  match op with
  | Token.Minus -> Some 14
  | Token.Bang -> Some 13
  | _ -> None

let infix_bp op =
  match op with
  | Token.Or -> Some (1, 2)
  | Token.Xor -> Some (3, 4)
  | Token.And -> Some (5, 6)
  | Token.Eq -> Some (7, 8)
  | Token.Less -> Some (7, 8)
  | Token.LessEq -> Some (7, 8)
  | Token.Great -> Some (7, 8)
  | Token.GreatEq -> Some (7, 8)
  | Token.Plus -> Some (9, 10)
  | Token.Minus -> Some (9, 10)
  | Token.Star -> Some (11, 12)
  | Token.Slash -> Some (11, 12)
  | Token.Percent -> Some (11, 12)
  | _ -> None

let rec eval ctx expr =
  match expr with
  | Value v -> v
  | Unop (op, e) ->
    let v = eval ctx e in
      (match op, v with
      | Neg, Int x -> Int (-x)
      | Not, Bool b -> Bool (not b)
      | _ -> raise (EvalError "unexpected unary operation")
      )
  | Binop (op, e1, e2) ->
    let (v1, v2) = (eval ctx e1, eval ctx e2) in
    (match op, v1, v2 with
    | Add, Int x1, Int x2 -> Int (x1 + x2)
    | Sub, Int x1, Int x2 -> Int (x1 - x2)
    | Mul, Int x1, Int x2 -> Int (x1 * x2)
    | Div, Int x1, Int x2 -> Int (x1 / x2)
    | Mod, Int x1, Int x2 -> Int (x1 mod x2)
    | And, Bool b1, Bool b2 -> Bool (b1 && b2)
    | Or, Bool b1, Bool b2 -> Bool (b1 || b2)
    | Xor, Bool b1, Bool b2 -> Bool (b1 <> b2)
    | Eq, _, _ ->  Bool (v1 = v2)
    | Less, Int x1, Int x2 -> Bool (x1 < x2)
    | LessEq, Int x1, Int x2 -> Bool (x1 <= x2)
    | Great, Int x1, Int x2 -> Bool (x1 > x2)
    | GreatEq, Int x1, Int x2 -> Bool (x1 >= x2)
    | _ -> raise (EvalError "unexpected binary operation")
    )
  | Var name -> List.assoc name ctx
  | Let (name, e1, e2) ->
    let v1 = eval ctx e1 in
      eval ((name, v1)::ctx) e2
  | If (c, e1, e2) ->
    let cond = (eval ctx c) in
      (match cond with
      | Bool b -> if b then (eval ctx e1) else (eval ctx e2)
      | _ -> raise (EvalError "unexpected condition in if expression")
      )

let rec parse_expr min_bp tokens =
  let (lhs, rest) = parse_prefix min_bp tokens in
    parse_infix min_bp lhs rest

and parse_prefix min_bp tokens =
  match tokens with
  | Token.Int x :: rest -> (Value (Int x), rest)
  | Token.True :: rest -> (Value (Bool true), rest)
  | Token.False :: rest -> (Value (Bool false), rest)
  | Token.Ident name :: rest -> (Var name, rest)
  | Token.Let :: Token.Ident name :: Token.Eq :: rest ->
    let bound_expr, after_bound = parse_expr min_bp rest in
      (match after_bound with
      | Token.In :: after_in ->
        let body_expr, remaining = parse_expr min_bp after_in in
          (Let (name, bound_expr, body_expr), remaining)
      | _ -> raise (ParseError "expected \"in\" after let binding"))
  | Token.If :: after_if ->
    let if_expr, after_if = parse_expr 0 after_if in
      (match after_if with
      | Token.Then :: after_then ->
        let then_expr, after_then = parse_expr 0 after_then in
          (match after_then with
          | Token.Else :: after_else ->
              let else_expr, after_else = parse_expr 0 after_else in
                (If (if_expr, then_expr, else_expr), after_else)
          | _ -> raise (ParseError "expected \"else\" after \"if\"")
          )
      | _ -> raise (ParseError "expected \"then\" after \"if\"")
      )
  | Token.LParen :: rest ->
    let inner_expr, after_expr = parse_expr 0 rest in
      (match after_expr with
      | Token.RParen :: rest' -> inner_expr, rest'
      | _ -> raise (ParseError "expected \")\"")
      )
  | op :: rest ->
    (match (prefix_bp op) with
    | None -> raise (ParseError "unexpected token in prefix position")
    | Some bp -> let next_expr, rest' = parse_expr bp rest in
      (match unop_of_token op with
      | None -> raise (ParseError (Printf.sprintf "unexpected token in prefix position: %s" (Token.to_string op)))
      | Some unop -> (Unop (unop, next_expr), rest')
      )
    )
  | [] -> raise (ParseError "unexpected end of input")

and parse_infix min_bp lhs tokens =
  match tokens with
  | op :: rest ->
    (match infix_bp op with
    | None -> (lhs, tokens)
    | Some (l_bp, r_bp) ->
      if l_bp < min_bp
      then (lhs, tokens)
      else let rhs, rest = parse_expr r_bp rest in
        (match binop_of_token op with
        | None -> raise (ParseError (Printf.sprintf "unexpected token in infix position: %s" (Token.to_string op)))
        | Some binop -> let new_lhs = Binop (binop, lhs, rhs) in
          parse_infix min_bp new_lhs rest
        )
    )
  | _ -> (lhs, tokens)

let parse tokens =
  match parse_expr 0 tokens with
  | (ast, [Token.Eof]) -> ast
  | (_, _) -> raise (ParseError "unexpected trailing tokens")
