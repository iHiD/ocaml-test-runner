open Maze

let shout text = print_endline (String.uppercase_ascii text)

let () =
  print_string "a";
  print_int 1; print_newline ();
  List.iter print_endline [ "b"; "c" ];
  Printf.printf "%d\t%s\n" 2 "tab";
  Format.printf "%s@." "format";
  output_string stdout "out\n";
  shout "d";
  move ();
  let print_endline _ = move () in
  print_endline "not a print"
