(* The compiler can't see through this, so a call wrapped in it is never the
   last thing its function does. keep_frames.ml wraps every call in main.ml. *)
external keep : 'a -> 'a = "%opaque"

(* The runtime's own exit, which runs none of the program's at_exit functions. *)
external sys_exit : int -> 'a = "caml_sys_exit"

let stop code =
  flush_all ();
  sys_exit code

let calls, replies =
  match (Sys.getenv_opt "INTEROP_CALLS", Sys.getenv_opt "INTEROP_REPLIES") with
  | Some calls, Some replies ->
      let calls = open_out calls in
      (calls, open_in replies)
  | _ ->
      prerr_endline "INTEROP_CALLS and INTEROP_REPLIES must name the two pipes.";
      exit 1

let caller_line () =
  let in_main slot =
    match Printexc.Slot.location slot with
    | Some { filename = "main.ml"; line_number; _ } -> Some line_number
    | _ -> None
  in
  match Printexc.backtrace_slots (Printexc.get_callstack 100) with
  | Some slots -> Option.value (Array.find_map in_main slots) ~default:0
  | None -> 0

let send name line args =
  output_string calls (String.concat "\t" (name :: string_of_int line :: args) ^ "\n");
  flush calls;
  let reply = try input_line replies with End_of_file -> stop 1 in
  match String.index_opt reply '\t' with
  | _ when reply = "done" -> stop 0
  | Some tab when String.sub reply 0 tab = "ok" ->
      String.sub reply (tab + 1) (String.length reply - tab - 1)
  | None when reply = "ok" -> ""
  | _ -> stop 1

(* An exception that nothing catches then prints the lines it passed through. *)
let () = Printexc.record_backtrace true
let () = ignore (send "program_started" 0 [])

(* Sends a call with the line of main.ml that made it, and returns the reply's value. *)
let exec name args = send name (caller_line ()) args
