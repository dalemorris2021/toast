exception TokenizeError of string

type token =
  | Int of int
  | Plus
  | Eof

let is_digit c = List.mem c ("0123456789" |> String.to_seq |> List.of_seq)

let is_whitespace c = List.mem c (" \r\n\t\x0C\x0B" |> String.to_seq |> List.of_seq)

let rec tokenize_helper src chars toks =
  match src with
  | h1::h2::t when is_digit h1 && is_digit h2 -> tokenize_helper (h2::t) (h1::chars) toks
  | h::t when is_digit h -> tokenize_helper t [] ((Int (h::chars |> List.rev |> List.to_seq |> String.of_seq |> int_of_string))::toks)
  | '+'::t -> tokenize_helper t [] (Plus::toks)
  | h::t when is_whitespace h -> tokenize_helper t [] toks
  | h::_ -> raise (TokenizeError (Printf.sprintf "unexpected character: %c" h))
  | [] -> Eof::toks |> List.rev

let tokenize src = tokenize_helper (src |> String.to_seq |> List.of_seq) [] []
