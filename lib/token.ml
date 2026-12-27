exception TokenizeError of string

type token =
  | Int of int
  | Plus
  | Minus
  | Star
  | Slash
  | Eof

let to_string tok =
  match tok with
  | Int x -> Printf.sprintf "%d" x
  | Plus -> "+"
  | Minus -> "-"
  | Star -> "*"
  | Slash -> "/"
  | Eof -> "EOF"

let is_digit c =
  match c with
  |'0' .. '9' -> true
  | _ -> false

let is_whitespace c = Char.Ascii.is_white c

let rec tokenize_helper src chars toks =
  match src with
  | h1::h2::rest when is_digit h1 && is_digit h2 -> tokenize_helper (h2::rest) (h1::chars) toks
  | h::rest when is_digit h -> tokenize_helper rest [] ((Int (h::chars |> List.rev |> List.to_seq |> String.of_seq |> int_of_string))::toks)
  | '+'::rest -> tokenize_helper rest [] (Plus::toks)
  | '-'::rest -> tokenize_helper rest [] (Minus::toks)
  | '*'::rest -> tokenize_helper rest [] (Star::toks)
  | '/'::rest -> tokenize_helper rest [] (Slash::toks)
  | h::rest when is_whitespace h -> tokenize_helper rest [] toks
  | h::_ -> raise (TokenizeError (Printf.sprintf "unexpected character: %c" h))
  | [] -> Eof::toks |> List.rev

let tokenize src = tokenize_helper (src |> String.to_seq |> List.of_seq) [] []
