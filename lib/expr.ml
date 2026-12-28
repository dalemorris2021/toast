exception ParseError of string

type unop =
  | Neg

type binop =
  | Add
  | Sub
  | Mul
  | Div

let binop_of_token token =
  match token with
  | Token.Plus -> Some Add
  | Token.Minus -> Some Sub
  | Token.Star -> Some Mul
  | Token.Slash -> Some Div
  | _ -> None

type expr =
  | Int of int
  | Unop of unop * expr
  | Binop of binop * expr * expr
  | Var of string
  | Let of string * expr * expr

let rec to_string expr =
  match expr with
  | Int x -> Printf.sprintf "%d" x
  | Unop (op, x) ->
    (match op with
    | Neg -> Printf.sprintf "-%s" (to_string x)
    )
  | Binop (op, x, y) ->
    (match op with
    | Add -> Printf.sprintf "%s+%s" (to_string x) (to_string y)
    | Sub -> Printf.sprintf "%s-%s" (to_string x) (to_string y)
    | Mul -> Printf.sprintf "%s*%s" (to_string x) (to_string y)
    | Div -> Printf.sprintf "%s/%s" (to_string x) (to_string y)
    )
  | Var s -> Printf.sprintf "%s " s
  | Let (s, e1, e2) -> Printf.sprintf "let %s = %s in %s" s (to_string e1) (to_string e2)

let prefix_bp op =
  match op with
  | Token.Minus -> Some 7
  | _ -> None

let infix_bp op =
  match op with
  | Token.Plus -> Some (1, 2)
  | Token.Minus -> Some (1, 2)
  | Token.Star -> Some (3, 4)
  | Token.Slash -> Some (3, 4)
  | _ -> None

let rec eval ctx expr =
  match expr with
  | Int x -> x
  | Unop (op, e) ->
    let v = eval ctx e in
    (match op with
    | Neg -> -v
    )
  | Binop (op, e1, e2) ->
    let (v1, v2) = (eval ctx e1, eval ctx e2) in
    (match op with
    | Add -> v1 + v2
    | Sub -> v1 - v2
    | Mul -> v1 * v2
    | Div -> v1 / v2
    )
  | Var s -> List.assoc s ctx
  | Let (s, e1, e2) ->
    let v1 = eval ctx e1 in
      eval ((s, v1)::ctx) e2

let rec parse_expr min_bp tokens =
  let (lhs, rest) = parse_prefix min_bp tokens in
    parse_infix min_bp lhs rest

and parse_prefix min_bp tokens =
  match tokens with
  | Token.Int x :: rest -> (Int x, rest)
  | Token.Ident name :: rest -> (Var name, rest)
  | Token.Minus :: rest ->
      (match (prefix_bp Token.Minus) with
      | None -> raise (ParseError "unexpected \"-\" in prefix position")
      | Some bp ->
          let next_expr, rest' = parse_prefix bp rest in
            (Unop (Neg, next_expr), rest')
      )
  | Token.Let :: Token.Ident name :: Token.Equal :: rest ->
    let bound_expr, after_bound = parse_expr min_bp rest in
      (match after_bound with
      | Token.In :: after_in ->
        let body_expr, remaining = parse_expr min_bp after_in in
          (Let (name, bound_expr, body_expr), remaining)
      | _ -> raise (ParseError "expected \"in\" after let binding"))
  | Token.LParen :: rest ->
    let inner_expr, after_expr = parse_expr 0 rest in
      (match after_expr with
      | Token.RParen :: rest' -> inner_expr, rest'
      | _ -> raise (ParseError "expected \")\"")
      )
  | token :: _ -> raise (ParseError (Printf.sprintf "unexpected token in prefix position: %s" (Token.to_string token)))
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
