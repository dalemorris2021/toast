exception TokenizeError of string

type token =
  | Int of int
  | Ident of string
  | Plus
  | Minus
  | Star
  | Slash
  | Percent
  | Let
  | In
  | Eq
  | LParen
  | RParen
  | True
  | False
  | Bang
  | And
  | Or
  | Xor
  | Less
  | LessEq
  | Great
  | GreatEq
  | If
  | Then
  | Else
  | Eof

let to_string tok =
  match tok with
  | Int x -> Printf.sprintf "%d" x
  | Ident s -> Printf.sprintf "%s" s
  | Plus -> "+"
  | Minus -> "-"
  | Star -> "*"
  | Slash -> "/"
  | Percent -> "%"
  | Let -> "let "
  | In -> " in "
  | Eq -> " = "
  | LParen -> "("
  | RParen -> ")"
  | True -> "true"
  | False -> "false"
  | Bang -> "!"
  | And -> " and "
  | Or -> " or "
  | Xor -> " xor "
  | Less -> " < "
  | LessEq -> " <= "
  | Great -> " > "
  | GreatEq -> " >= "
  | If -> "if "
  | Then -> " then "
  | Else -> " else "
  | Eof -> "EOF"

let is_digit c =
  match c with
  |'0' .. '9' -> true
  | _ -> false

let is_alpha c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' -> true
  | _ -> false

let is_ident_start c = is_alpha c || (fun x -> x == '_') c

let is_ident_any c = is_ident_start c || is_digit c

let is_whitespace c = Char.Ascii.is_white c

let tokenize_word word =
  match word with
  | "let" -> Let
  | "in" -> In
  | "true" -> True
  | "false" -> False
  | "and" -> And
  | "or" -> Or
  | "xor" -> Xor
  | "if" -> If
  | "then" -> Then
  | "else" -> Else
  | s -> Ident s

let rec after_comment src =
  match src with
  | '*'::')'::rest -> rest
  | _::rest -> after_comment rest
  | _ -> raise (TokenizeError "expected ")

let rec tokenize_helper chars toks src =
  match src, chars with
  | '('::'*'::rest, _ -> tokenize_helper [] toks (after_comment rest)
  | h1::h2::rest, _ when is_digit h1 && is_digit h2 -> tokenize_helper (h1::chars) toks (h2::rest)
  | h::rest, _ when is_digit h -> tokenize_helper [] (Int ((h::chars) |> List.rev |> List.to_seq |> String.of_seq |> int_of_string) :: toks) rest
  | h1::h2::rest, chars when chars == [] && is_ident_start h1 && is_ident_any h2 -> tokenize_helper (h1::chars) toks (h2::rest)
  | h::rest, chars when chars == [] && is_ident_start h -> tokenize_helper [] (tokenize_word ((h::[]) |> List.rev |> List.to_seq |> String.of_seq) :: toks) rest
  | h1::h2::rest, chars when chars != [] && is_ident_any h1 && is_ident_any h2 -> tokenize_helper (h1::chars) toks (h2::rest)
  | h::rest, chars when chars != [] && is_ident_any h -> tokenize_helper [] (tokenize_word ((h::chars) |> List.rev |> List.to_seq |> String.of_seq)::toks) rest
  | '+'::rest, _ -> tokenize_helper [] (Plus::toks) rest
  | '-'::rest, _ -> tokenize_helper [] (Minus::toks) rest
  | '*'::rest, _ -> tokenize_helper [] (Star::toks) rest
  | '/'::rest, _ -> tokenize_helper [] (Slash::toks) rest
  | '%'::rest, _ -> tokenize_helper [] (Percent::toks) rest
  | '='::rest, _ -> tokenize_helper [] (Eq::toks) rest
  | '('::rest, _ -> tokenize_helper [] (LParen::toks) rest
  | ')'::rest, _ -> tokenize_helper [] (RParen::toks) rest
  | '!'::rest, _ -> tokenize_helper [] (Bang::toks) rest
  | '<'::'='::rest, _ -> tokenize_helper [] (LessEq::toks) rest
  | '<'::rest, _ -> tokenize_helper [] (Less::toks) rest
  | '>'::'='::rest, _ -> tokenize_helper [] (GreatEq::toks) rest
  | '>'::rest, _ -> tokenize_helper [] (Great::toks) rest
  | h::rest, _ when is_whitespace h -> tokenize_helper [] toks rest
  | h::_, _ -> raise (TokenizeError (Printf.sprintf "unexpected character: %c" h))
  | [], _ -> Eof::toks |> List.rev

let tokenize src = tokenize_helper [] [] (src |> String.to_seq |> List.of_seq)
