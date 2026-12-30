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

(* A runner sends its own events on the calls pipe. They wait in the channel
   with the calls, which keeps them in order, and every call flushes them. *)
let () = at_exit (fun () -> flush calls)

let features = String.split_on_char ' ' (Option.value (Sys.getenv_opt "WORLDS_FEATURES") ~default:"")

let escape text =
  let b = Buffer.create (String.length text) in
  String.iter
    (function
      | '\t' -> Buffer.add_string b "\\t"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\\' -> Buffer.add_string b "\\\\"
      | c -> Buffer.add_char b c)
    text;
  Buffer.contents b

let event fields =
  output_string calls (String.concat "\t" fields);
  output_char calls '\n'

(* keep_frames.ml adds calls to these when a runner traces the program. *)

let lines_sent = ref 0
let tracing = ref true

let line n =
  if !tracing then begin
    incr lines_sent;
    if !lines_sent > 10_000 then begin
      tracing := false;
      event [ "@lines_stopped"; string_of_int n ]
    end
    else event [ "@line_started"; string_of_int n ]
  end

let var n name show value = if !tracing then event [ "@variable_changed"; string_of_int n; name; escape (show value) ]

(* Exceptions and functions in main.ml are named Dune__exe__Main.<name>. *)
let own_name name =
  let prefix = "Dune__exe__Main." in
  if String.starts_with ~prefix name then String.sub name (String.length prefix) (String.length name - String.length prefix)
  else if name = "Dune__exe__Main" then ""
  else name

(* Values shown as OCaml writes them, from the types in the first build's typed tree. *)
module Show = struct
  let int = string_of_int
  let float = string_of_float
  let bool = string_of_bool
  let string = Printf.sprintf "%S"
  let char = Printf.sprintf "%C"
  let bytes b = Printf.sprintf "%S" (Bytes.to_string b)
  let unit () = "()"
  let int32 = Printf.sprintf "%ldl"
  let int64 = Printf.sprintf "%LdL"
  let nativeint = Printf.sprintf "%ndn"
  let exn e = own_name (Printexc.to_string e)
  let fn _ = "<fun>"
  let abstr _ = "<abstr>"

  (* A polymorphic value is shown from its form in memory. A number shows as
     itself, but true shows as 1 and 'a' as 97. *)
  let poly value =
    let r = Obj.repr value in
    if Obj.is_int r then string_of_int (Obj.obj r)
    else if Obj.tag r = Obj.string_tag then string (Obj.obj r)
    else if Obj.tag r = Obj.double_tag then float (Obj.obj r)
    else "<poly>"

  (* A value inside another needs brackets if it has a space in it, as Some (-1) does. *)
  let inner text =
    let bracketed = text <> "" && (match text.[0] with '(' | '[' | '{' | '"' | '\'' -> true | _ -> false) in
    if bracketed || not (String.exists (fun c -> c = ' ' || c = '-') text) then text else "(" ^ text ^ ")"

  (* Long lists show their first 100 items. *)
  let items show xs =
    let rec take n = function
      | [] -> []
      | _ when n = 0 -> [ "..." ]
      | x :: rest -> show x :: take (n - 1) rest
    in
    String.concat "; " (take 100 xs)

  let list show xs = "[" ^ items show xs ^ "]"
  let array show xs = "[|" ^ items show (Array.to_list xs) ^ "|]"
  let option show = function None -> "None" | Some v -> "Some " ^ inner (show v)
  let ref_ show r = "ref " ^ inner (show !r)
  let result ok error = function Ok v -> "Ok " ^ inner (ok v) | Error e -> "Error " ^ inner (error e)
  let tuple parts = "(" ^ String.concat ", " parts ^ ")"
  let label name text = "~" ^ name ^ ":" ^ inner text
  let record fields = "{ " ^ String.concat "; " (List.map (fun (name, text) -> name ^ " = " ^ text) fields) ^ " }"

  let constr name = function
    | [] -> name
    | [ arg ] -> name ^ " " ^ inner arg
    | args -> name ^ " " ^ tuple args

  (* A table shows its pairs, and a buffer, queue or stack its contents. *)
  let hashtbl key value table = list (fun (k, v) -> tuple [ key k; value v ]) (List.of_seq (Hashtbl.to_seq table))
  let buffer b = string (Buffer.contents b)
  let queue show q = list show (List.of_seq (Queue.to_seq q))
  let stack show s = list show (List.of_seq (Stack.to_seq s))
end

(* Prints that send their text and line as @stdout_written, in place of writing to stdout. *)
module Out = struct
  let written n text = if text <> "" then event [ "@stdout_written"; string_of_int n; escape text ]
  let print_string n s = written n s
  let print_endline n s = written n (s ^ "\n")
  let print_int n i = written n (string_of_int i)
  let print_float n f = written n (string_of_float f)
  let print_char n c = written n (String.make 1 c)
  let print_bytes n b = written n (Bytes.to_string b)
  let print_newline n () = written n "\n"
  let printf n format = Printf.ksprintf (written n) format
  let format_printf n format = Format.kasprintf (written n) format
end

(* For a runner that announces programs.structured_errors, an exception that
   nothing catches is sent as @error_raised, with a frame for each line of
   main.ml it passed through, innermost first. It still prints as it would. *)
let raised exn backtrace =
  let text =
    Printf.sprintf "Fatal error: exception %s\n%s" (Printexc.to_string exn)
      (Printexc.raw_backtrace_to_string backtrace)
  in
  prerr_string text;
  flush stderr;
  let frames =
    match Printexc.backtrace_slots backtrace with
    | None -> []
    | Some slots ->
        List.filter_map
          (fun slot ->
            match Printexc.Slot.location slot with
            | Some ({ filename = "main.ml"; _ } as l) -> Some (l, own_name (Option.value (Printexc.Slot.name slot) ~default:""))
            | _ -> None)
          (Array.to_list slots)
  in
  let name = own_name (Printexc.exn_slot_name exn) in
  let message =
    match exn with
    | Failure m | Invalid_argument m | Sys_error m -> m
    | _ -> own_name (Printexc.to_string exn)
  in
  let message = if message = name then "" else message in
  let place =
    match frames with
    | (l, _) :: _ ->
        [ string_of_int l.line_number; escape name; escape message; "file"; "main.ml";
          "start_column"; string_of_int (l.start_char + 1); "end_line"; string_of_int l.end_line;
          "end_column"; string_of_int (l.end_col + 1) ]
    | [] -> [ ""; escape name; escape message ]
  in
  event (("@error_raised" :: "runtime" :: place) @ [ "raw"; escape text ]);
  List.iteri
    (fun i ((l : Printexc.location), name) ->
      if i < 100 then event [ "@error_frame_added"; string_of_int l.line_number; "main.ml"; name ])
    frames;
  flush calls

let () = if List.mem "programs.structured_errors" features then Printexc.set_uncaught_exception_handler raised

(* Sends a call with the line of main.ml that made it, and returns the reply's value. *)
let exec name args = send name (caller_line ()) args
