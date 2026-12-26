(** Moves the character one cell forward. *)
let move () = ignore (Interop.exec "move" [])

(** Turns the character 90 degrees to its left. *)
let turn_left () = ignore (Interop.exec "turn_left" [])

(** Turns the character 90 degrees to its right. *)
let turn_right () = ignore (Interop.exec "turn_right" [])

(** Says whether the cell ahead of the character is free. *)
let can_move () = Interop.exec "can_move" [] = "true"

(** Says whether the cell to the character's left is free. *)
let can_turn_left () = Interop.exec "can_turn_left" [] = "true"

(** Says whether the cell to the character's right is free. *)
let can_turn_right () = Interop.exec "can_turn_right" [] = "true"
