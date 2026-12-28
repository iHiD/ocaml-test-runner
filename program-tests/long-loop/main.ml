open Maze

let () =
  let total = ref 0 in
  for _ = 1 to 20_000 do
    total := !total + 1
  done;
  if !total > 0 then move ()
