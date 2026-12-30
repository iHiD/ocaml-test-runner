open Maze

(* keep_frames.ml writes a printer for this type that OCaml can't type,
   so the traced build fails and the program runs untraced. *)
type 'a nested = Flat of 'a | Nested of 'a list nested

let () =
  let n = Nested (Flat [ 1 ]) in
  let unused = 1 in
  ignore n;
  move ()
