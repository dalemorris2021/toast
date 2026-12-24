exception ParseError of string

type expr =
  | Int of int
  | Plus of expr * expr

let rec eval ctx expr =
  match expr with
  | Int x -> x
  | Plus (x, y) -> (eval ctx x) + (eval ctx y)

let rec parse_expr toks =
  let (lhs, rest) = parse_term toks in
    parse_expr_rest lhs rest

and parse_expr_rest acc toks =
  match toks with
  | Token.Plus :: rest -> let (rhs, rest) = parse_term rest in
    parse_expr_rest (Plus (acc, rhs)) rest
  | _ -> (acc, toks)

and parse_term (toks : Token.token list) : expr * Token.token list =
  match toks with
  | Token.Int n :: rest -> (Int n, rest)
  | _ -> raise (ParseError "expected integer")

let parse toks =
  match parse_expr toks with
  | (ast, [Token.Eof]) -> ast
  | (_, _) -> raise (ParseError "unexpected trailing tokens")
