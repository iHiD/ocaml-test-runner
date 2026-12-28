open Maze

exception Blocked of string

let walk steps =
  if steps > 1 then raise (Blocked "wall ahead");
  move ()

let () =
  walk 1;
  walk 2
