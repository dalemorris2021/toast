open Toast

let token_to_string tok =
  match tok with
  | Token.Int x -> Printf.sprintf "Int %d" x
  | Token.Plus -> "Plus +"
  | Token.Eof -> "EOF"

let rec expr_to_string expr =
  match expr with
  | Expr.Int x -> Printf.sprintf "%d" x
  | Expr.Plus (x, y) -> Printf.sprintf "%s + %s" (expr_to_string x) (expr_to_string y)

let print_toks toks = List.iter print_endline (List.map token_to_string toks)

let read_file filename = In_channel.with_open_text filename In_channel.input_all

let () =
  let program_name = Sys.argv.(0) in
    if Array.length Sys.argv != 2 then (
      Printf.eprintf "usage: %s <file>\n" program_name;
      exit 1
    );

    let filename = Sys.argv.(1) in
      let src = read_file filename in
        let toks = Token.tokenize src in
          let ast = Expr.parse toks in
            Printf.printf "%d\n" (Expr.eval () ast)
