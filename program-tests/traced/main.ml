open Maze

type turn = Left | Around

let turn = function
  | Left -> turn_left ()
  | Around ->
      turn_left ();
      turn_left ()

let steps_to_wall () =
  let steps = ref 0 in
  while can_move () && !steps < 2 do
    move ();
    incr steps
  done;
  !steps

let () =
  let walked = steps_to_wall () in
  turn Around; move ();
  for i = 1 to 2 do
    if i > 0 then turn Left
  done;
  let last = { contents = walked } in
  ignore last
