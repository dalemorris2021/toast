exception ParseError of string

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
  | Binop of binop * expr * expr

let rec to_string expr =
  match expr with
  | Int x -> Printf.sprintf "%d" x
  | Binop (op, x, y) ->
    (match op with
    | Add -> Printf.sprintf "%s+%s" (to_string x) (to_string y)
    | Sub -> Printf.sprintf "%s-%s" (to_string x) (to_string y)
    | Mul -> Printf.sprintf "%s*%s" (to_string x) (to_string y)
    | Div -> Printf.sprintf "%s/%s" (to_string x) (to_string y)
    )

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
  | Binop (op, x, y) ->
    (match op with
    | Add -> (eval ctx x) + (eval ctx y)
    | Sub -> (eval ctx x) - (eval ctx y)
    | Mul -> (eval ctx x) * (eval ctx y)
    | Div -> (eval ctx x) / (eval ctx y)
    )

let rec parse_expr min_bp tokens =
  let (lhs, rest) = parse_prefix min_bp tokens in
    parse_infix min_bp lhs rest

and parse_prefix min_bp tokens =
  match tokens with
  | Token.Int x :: rest -> (Int x, rest)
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
          parse_infix min_bp new_lhs rest)
    )
  | _ -> (lhs, tokens)

let parse tokens =
  match parse_expr 0 tokens with
  | (ast, [Token.Eof]) -> ast
  | (_, _) -> raise (ParseError "unexpected trailing tokens")
