open Maze

let turn_around () =
  turn_left ();
  turn_left ()

let () =
  move ();
  turn_around ();
  if can_move () then move ();
  print_endline "Finished"
