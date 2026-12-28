open Toast

let print_toks toks = List.iter print_endline (List.map Token.to_string toks)

let read_file filename = In_channel.with_open_text filename In_channel.input_all

let () =
  let program_name = Sys.argv.(0) in
    if Array.length Sys.argv != 2 then begin
      Printf.eprintf "usage: %s <file>\n" program_name;
      exit 1
    end;

    let filename = Sys.argv.(1) in
    let src = read_file filename in
    let toks = Token.tokenize src in
    let ast = Expr.parse toks in
    Printf.printf "%s\n" (Expr.value_to_string (Expr.eval [] ast))
