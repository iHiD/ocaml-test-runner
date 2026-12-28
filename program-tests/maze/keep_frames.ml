(* OCaml turns the last call in a function into a jump, and the function then
   has no frame on the stack for Interop to read the caller's line from. This
   rewrites main.ml before it is compiled, so that every call returns to the
   function that made it.

   A runner that traces the program builds it once as it is, then builds it
   again with WORLDS_CMT naming the first build's typed tree of main.ml and
   WORLDS_FEATURES listing programs.executed_lines, programs.stdout_per_line
   or both. The typed tree gives the type of every variable, so each one can
   be shown in OCaml's own syntax, and the function behind every name, so a
   student's own print_endline is left alone. *)

open Parsetree

let keep = Ast_helper.Exp.ident (Location.mknoloc (Parse.longident (Lexing.from_string "Interop.keep")))

let keep_calls mapper expression =
  let expression = Ast_mapper.default_mapper.expr mapper expression in
  match expression.pexp_desc with
  | Pexp_apply _ ->
      let loc = { expression.pexp_loc with loc_ghost = true } in
      Ast_helper.Exp.apply ~loc keep [ (Nolabel, expression) ]
  | _ -> expression

let features = String.split_on_char ' ' (Option.value (Sys.getenv_opt "WORLDS_FEATURES") ~default:"")

let typed =
  match Sys.getenv_opt "WORLDS_CMT" with
  | None | Some "" -> None
  | Some path -> (
      match (Cmt_format.read_cmt path).cmt_annots with
      | Implementation structure -> Some structure
      | _ -> None)

let lines = typed <> None && List.mem "programs.executed_lines" features
let prints = typed <> None && List.mem "programs.stdout_per_line" features

(* The typed tree, looked up by each node's place in main.ml. *)

let key (loc : Location.t) = (loc.loc_start.pos_cnum, loc.loc_end.pos_cnum)
let variables : (int * int, Types.type_expr) Hashtbl.t = Hashtbl.create 64
let names : (int * int, Types.type_expr * Path.t) Hashtbl.t = Hashtbl.create 64
let types_at : (int * int, string * Types.type_declaration) Hashtbl.t = Hashtbl.create 8
let own_types : (string, string) Hashtbl.t = Hashtbl.create 8

let () =
  match typed with
  | None -> ()
  | Some structure ->
      let open Tast_iterator in
      let pat : type k. iterator -> k Typedtree.general_pattern -> unit =
       fun it p ->
        (match p.pat_desc with
        | Tpat_var (_, name, _) | Tpat_alias (_, _, name, _, _) ->
            Hashtbl.replace variables (key name.loc) p.pat_type
        | _ -> ());
        default_iterator.pat it p
      in
      let expr it (e : Typedtree.expression) =
        (match e.exp_desc with
        | Texp_ident (path, _, _) -> Hashtbl.replace names (key e.exp_loc) (e.exp_type, path)
        | _ -> ());
        default_iterator.expr it e
      in
      let it = { default_iterator with pat; expr } in
      it.structure it structure;
      List.iter
        (fun (item : Typedtree.structure_item) ->
          match item.str_desc with
          | Tstr_type (_, declarations) ->
              List.iter
                (fun (d : Typedtree.type_declaration) ->
                  Hashtbl.replace types_at (key d.typ_loc) (d.typ_name.txt, d.typ_type);
                  Hashtbl.replace own_types (Ident.unique_name d.typ_id) d.typ_name.txt)
                declarations
          | _ -> ())
        structure.str_items

(* Source text of a function that shows a value of type [ty], in OCaml's own
   syntax. [params] names the functions passed in for a type's parameters. *)
let rec show params ty =
  let show = show params in
  let apply f args = "(" ^ String.concat " " (f :: List.map show args) ^ ")" in
  match Types.get_desc ty with
  | Tvar _ | Tunivar _ -> (
      match List.assoc_opt (Types.get_id ty) params with Some p -> p | None -> "Interop.Show.poly")
  | Tarrow _ -> "Interop.Show.fn"
  | Tpoly (ty, _) -> show ty
  | Ttuple parts ->
      let parts = List.mapi (fun i (label, ty) -> (label, Printf.sprintf "__worlds_%d" i, ty)) parts in
      let pattern =
        List.map (fun (label, v, _) -> match label with Some l -> Printf.sprintf "~%s:%s" l v | None -> v) parts
      in
      let shown =
        List.map
          (fun (label, v, ty) ->
            match label with
            | Some l -> Printf.sprintf "Interop.Show.label %S (%s %s)" l (show ty) v
            | None -> Printf.sprintf "%s %s" (show ty) v)
          parts
      in
      Printf.sprintf "(fun (%s) -> Interop.Show.tuple [%s])" (String.concat ", " pattern) (String.concat "; " shown)
  | Tconstr (Pident id, args, _) when Hashtbl.mem own_types (Ident.unique_name id) ->
      apply ("__worlds_show_" ^ Hashtbl.find own_types (Ident.unique_name id)) args
  | Tconstr (path, args, _) -> (
      let predef = [ (Predef.path_int, "int"); (Predef.path_float, "float"); (Predef.path_bool, "bool");
                     (Predef.path_string, "string"); (Predef.path_char, "char"); (Predef.path_bytes, "bytes");
                     (Predef.path_unit, "unit"); (Predef.path_int32, "int32"); (Predef.path_int64, "int64");
                     (Predef.path_nativeint, "nativeint"); (Predef.path_exn, "exn"); (Predef.path_list, "list");
                     (Predef.path_array, "array"); (Predef.path_option, "option") ] in
      let name =
        match List.find_opt (fun (p, _) -> Path.same p path) predef with
        | Some (_, name) -> name
        | None -> (
            match Path.name path with
            | "Stdlib.Int.t" -> "int" | "Stdlib.Float.t" -> "float" | "Stdlib.Bool.t" -> "bool"
            | "Stdlib.String.t" -> "string" | "Stdlib.Char.t" -> "char" | "Stdlib.Bytes.t" -> "bytes"
            | "Stdlib.Unit.t" -> "unit" | "Stdlib.List.t" -> "list" | "Stdlib.Array.t" -> "array"
            | "Stdlib.Option.t" -> "option" | "Stdlib.ref" -> "ref_"
            | "Stdlib.result" | "Stdlib.Result.t" -> "result"
            | "Stdlib.Hashtbl.t" -> "hashtbl" | "Stdlib.Buffer.t" -> "buffer"
            | "Stdlib.Queue.t" -> "queue" | "Stdlib.Stack.t" -> "stack"
            | _ -> "abstr")
      in
      match (name, args) with
      | "abstr", _ -> "Interop.Show.abstr"
      | _ -> apply ("Interop.Show." ^ name) args)
  | _ -> "Interop.Show.poly"

(* Source text of a function __worlds_show_<name> for a type declared in main.ml. *)
let printer name (d : Types.type_declaration) =
  let params = List.mapi (fun i ty -> (Types.get_id ty, Printf.sprintf "__worlds_p%d" i)) d.type_params in
  let show = show params in
  let annotation =
    match params with
    | [] -> name
    | [ _ ] -> "_ " ^ name
    | _ -> "(" ^ String.concat ", " (List.map (fun _ -> "_") params) ^ ") " ^ name
  in
  let record value (labels : Types.label_declaration list) =
    Printf.sprintf "Interop.Show.record [%s]"
      (String.concat "; "
         (List.map
            (fun (l : Types.label_declaration) ->
              let field = Ident.name l.ld_id in
              Printf.sprintf "(%S, %s %s.%s)" field (show l.ld_type) value field)
            labels))
  in
  let body =
    match (d.type_kind, d.type_manifest) with
    | Type_record (labels, _), _ -> record "__worlds_v" labels
    | Type_variant (constructors, _), _ ->
        "match __worlds_v with "
        ^ String.concat " "
            (List.map
               (fun (c : Types.constructor_declaration) ->
                 let n = Ident.name c.cd_id in
                 match c.cd_args with
                 | Cstr_tuple [] -> Printf.sprintf "| %s -> Interop.Show.constr %S []" n n
                 | Cstr_tuple tys ->
                     let vs = List.mapi (fun i _ -> Printf.sprintf "__worlds_%d" i) tys in
                     Printf.sprintf "| %s (%s) -> Interop.Show.constr %S [%s]" n (String.concat ", " vs) n
                       (String.concat "; " (List.map2 (fun v ty -> show ty ^ " " ^ v) vs tys))
                 | Cstr_record labels ->
                     Printf.sprintf "| %s __worlds_r -> Interop.Show.constr %S [%s]" n n (record "__worlds_r" labels))
               constructors)
    | _, Some ty -> show ty ^ " __worlds_v"
    | _ -> "Interop.Show.abstr __worlds_v"
  in
  Printf.sprintf "__worlds_show_%s %s = fun (__worlds_v : %s) -> %s" name
    (String.concat " " (List.map snd params)) annotation body

(* Code that the tracer adds takes the place of the line it serves, so it
   never moves the student's own lines. *)
let relocate line =
  let at (_ : Lexing.position) = { Lexing.pos_fname = "main.ml"; pos_lnum = line; pos_bol = 0; pos_cnum = 0 } in
  let location _ (l : Location.t) = { Location.loc_start = at l.loc_start; loc_end = at l.loc_end; loc_ghost = true } in
  { Ast_mapper.default_mapper with location }

let code line text =
  let m = relocate line in
  m.expr m (Parse.expression (Lexing.from_string text))

let line_of (e : expression) = e.pexp_loc.loc_start.pos_lnum
let pattern_line (p : pattern) = p.ppat_loc.loc_start.pos_lnum
let sequence a b = Ast_helper.Exp.sequence ~loc:{ b.pexp_loc with loc_ghost = true } a b
let before es body = List.fold_right sequence es body
let mark line e = sequence (code line (Printf.sprintf "Interop.line %d" line)) e

let rec is_function (e : expression) =
  match e.pexp_desc with
  | Pexp_function _ -> true
  | Pexp_constraint (e, _) | Pexp_newtype (_, e) -> is_function e
  | _ -> false

let rec variables_of (p : pattern) =
  match p.ppat_desc with
  | Ppat_var name -> [ name ]
  | Ppat_alias (p, name) -> name :: variables_of p
  | Ppat_tuple (ps, _) -> List.concat_map (fun (_, p) -> variables_of p) ps
  | Ppat_construct (_, Some (_, p)) | Ppat_variant (_, Some p) -> variables_of p
  | Ppat_record (fields, _) -> List.concat_map (fun (_, p) -> variables_of p) fields
  | Ppat_array ps -> List.concat_map variables_of ps
  | Ppat_or (p, _) | Ppat_constraint (p, _) | Ppat_lazy p | Ppat_open (_, p) | Ppat_exception p -> variables_of p
  | _ -> []

(* A call that sends a variable's new value. Variables whose names start with
   "_" are the student's way of saying they aren't used, so they are left out. *)
let report line (name : string Asttypes.loc) =
  match Hashtbl.find_opt variables (key name.loc) with
  | Some ty when lines && name.txt.[0] <> '_' ->
      [ code line (Printf.sprintf "Interop.var %d %S %s %s" line name.txt (show [] ty) name.txt) ]
  | _ -> []

let reports p = List.concat_map (report (pattern_line p)) (variables_of p)

(* A local variable changed by the call it is passed to, such as x in [x := 2]
   or [incr x]. *)
let changes =
  [ "Stdlib.:="; "Stdlib.incr"; "Stdlib.decr"; "Stdlib.Array.set"; "Stdlib.Array.fill";
    "Stdlib.Array.sort"; "Stdlib.Array.stable_sort"; "Stdlib.Array.fast_sort"; "Stdlib.Array.shuffle";
    "Stdlib.Array.map_inplace"; "Stdlib.Array.mapi_inplace"; "Stdlib.Bytes.set"; "Stdlib.Bytes.fill";
    "Stdlib.Hashtbl.add"; "Stdlib.Hashtbl.replace"; "Stdlib.Hashtbl.remove"; "Stdlib.Hashtbl.clear";
    "Stdlib.Hashtbl.reset"; "Stdlib.Hashtbl.filter_map_inplace"; "Stdlib.Queue.add"; "Stdlib.Queue.push";
    "Stdlib.Queue.clear"; "Stdlib.Stack.push"; "Stdlib.Stack.clear"; "Stdlib.Buffer.clear";
    "Stdlib.Buffer.reset"; "Stdlib.Buffer.truncate"; "Stdlib.Buffer.add_char"; "Stdlib.Buffer.add_string";
    "Stdlib.Buffer.add_bytes"; "Stdlib.Buffer.add_substring"; "Stdlib.Buffer.add_buffer" ]

let path_at (e : expression) =
  match e.pexp_desc with
  | Pexp_ident _ -> Option.map snd (Hashtbl.find_opt names (key e.pexp_loc))
  | _ -> None

let changed (target : expression) =
  match (target.pexp_desc, Hashtbl.find_opt names (key target.pexp_loc)) with
  | Pexp_ident { txt = Lident x; _ }, Some (ty, Pident _) when x.[0] <> '_' ->
      let line = line_of target in
      [ code line (Printf.sprintf "Interop.var %d %S %s %s" line x (show [] ty) x) ]
  | _ -> []

(* Prints become ones that know their line. *)
let print_functions =
  [ ("Stdlib.print_string", "print_string"); ("Stdlib.print_endline", "print_endline");
    ("Stdlib.print_int", "print_int"); ("Stdlib.print_float", "print_float");
    ("Stdlib.print_char", "print_char"); ("Stdlib.print_bytes", "print_bytes");
    ("Stdlib.print_newline", "print_newline"); ("Stdlib.Printf.printf", "printf");
    ("Stdlib.Format.printf", "format_printf"); ("Stdlib.Format.print_string", "print_string");
    ("Stdlib.Format.print_newline", "print_newline") ]

let channel_functions =
  [ ("Stdlib.Printf.fprintf", "Stdlib.stdout", "printf"); ("Stdlib.output_string", "Stdlib.stdout", "print_string");
    ("Stdlib.output_char", "Stdlib.stdout", "print_char"); ("Stdlib.output_bytes", "Stdlib.stdout", "print_bytes");
    ("Stdlib.Format.fprintf", "Stdlib.Format.std_formatter", "format_printf") ]

let print_at e =
  if not prints then None
  else Option.bind (path_at e) (fun p -> List.assoc_opt (Path.name p) print_functions)

let out line name = code line (Printf.sprintf "(Interop.Out.%s %d)" name line)

let rec expr (m : Ast_mapper.mapper) (e : expression) =
  match print_at e with
  | Some name -> out (line_of e) name
  | None -> (
      let line = line_of e in
      match e.pexp_desc with
      | Pexp_apply (f, (Nolabel, channel) :: rest)
        when prints
             && List.exists
                  (fun (fn, ch, _) ->
                    Option.map Path.name (path_at f) = Some fn && Option.map Path.name (path_at channel) = Some ch)
                  channel_functions ->
          let _, _, name = List.find (fun (fn, _, _) -> Option.map Path.name (path_at f) = Some fn) channel_functions in
          let rest = List.map (fun (l, a) -> (l, m.expr m a)) rest in
          if rest = [] then out line name else { e with pexp_desc = Pexp_apply (out line name, rest) }
      | _ when not lines -> Ast_mapper.default_mapper.expr m e
      | Pexp_sequence _ -> block m line e
      | Pexp_let (flag, bindings, body) ->
          let bindings =
            List.map
              (fun vb ->
                { vb with pvb_expr = (if is_function vb.pvb_expr then m.expr m vb.pvb_expr else block m line vb.pvb_expr) })
              bindings
          in
          let changes = List.concat_map (fun vb -> if is_function vb.pvb_expr then [] else reports vb.pvb_pat) bindings in
          { e with pexp_desc = Pexp_let (flag, bindings, before changes (block m line body)) }
      | Pexp_function (params, constraint_, body) ->
          let params =
            List.map
              (fun prm ->
                match prm.pparam_desc with
                | Pparam_val (label, default, p) ->
                    { prm with pparam_desc = Pparam_val (label, Option.map (m.expr m) default, p) }
                | Pparam_newtype _ -> prm)
              params
          in
          let changes =
            List.concat_map (fun prm -> match prm.pparam_desc with Pparam_val (_, _, p) -> reports p | _ -> []) params
          in
          let body =
            match body with
            | Pfunction_body b -> Pfunction_body (entered m changes (pattern_lines params) b)
            | Pfunction_cases (cases, loc, attrs) when changes = [] ->
                Pfunction_cases (List.map (case m (-1)) cases, loc, attrs)
            | Pfunction_cases (cases, loc, attrs) ->
                let inner = Ast_helper.Exp.function_ ~loc [] None (Pfunction_cases (List.map (case m (-1)) cases, loc, attrs)) in
                Pfunction_body (before changes inner)
          in
          { e with pexp_desc = Pexp_function (params, constraint_, body) }
      | Pexp_match (scrutinee, cases) -> { e with pexp_desc = Pexp_match (m.expr m scrutinee, List.map (case m line) cases) }
      | Pexp_try (body, cases) -> { e with pexp_desc = Pexp_try (block m line body, List.map (case m line) cases) }
      | Pexp_ifthenelse (c, a, b) ->
          { e with pexp_desc = Pexp_ifthenelse (m.expr m c, block m line a, Option.map (block m line) b) }
      | Pexp_while (c, body) -> { e with pexp_desc = Pexp_while (m.expr m c, block m line body) }
      | Pexp_for (p, a, b, direction, body) ->
          let index =
            match p.ppat_desc with
            | Ppat_var name when name.txt.[0] <> '_' ->
                [ code line (Printf.sprintf "Interop.var %d %S Interop.Show.int %s" line name.txt name.txt) ]
            | _ -> []
          in
          { e with pexp_desc = Pexp_for (p, m.expr m a, m.expr m b, direction, entered m index [ line ] body) }
      | Pexp_setfield (target, field, value) ->
          let set = { e with pexp_desc = Pexp_setfield (m.expr m target, field, m.expr m value) } in
          List.fold_left sequence set (changed target)
      | Pexp_apply (f, (Nolabel, target) :: _)
        when List.mem (Option.value (Option.map Path.name (path_at f)) ~default:"") changes ->
          let call = Ast_mapper.default_mapper.expr m e in
          List.fold_left (fun call c -> sequence call c) call (changed target)
      | _ -> Ast_mapper.default_mapper.expr m e)

and pattern_lines params =
  List.filter_map (fun prm -> match prm.pparam_desc with Pparam_val (_, _, p) -> Some (pattern_line p) | _ -> None) params

(* A statement: it sends its line before it runs, unless the code around it has
   just sent the same line. [last] is the line of the statement before it. *)
and block (m : Ast_mapper.mapper) last e =
  match e.pexp_desc with
  | Pexp_sequence (a, b) ->
      let a' = block m last a in
      { e with pexp_desc = Pexp_sequence (a', block m (line_of a) b) }
  | _ ->
      let e' = expr m e in
      if line_of e = last then e' else mark (line_of e) e'

(* The body of a function, loop or case, after [changes] have been sent for the
   variables it binds on [binding_lines]. A body on the same line sends its
   line first, then the changes. *)
and entered (m : Ast_mapper.mapper) changes binding_lines body =
  let line = line_of body in
  if changes = [] then block m (-1) body
  else if List.mem line binding_lines then mark line (before changes (block m line body))
  else before changes (block m (-1) body)

and case (m : Ast_mapper.mapper) last c =
  let changes = reports c.pc_lhs in
  let guard = Option.map (m.expr m) c.pc_guard in
  let rhs =
    if changes = [] then block m last c.pc_rhs
    else if line_of c.pc_rhs = pattern_line c.pc_lhs then
      let body = before changes (expr m c.pc_rhs) in
      if line_of c.pc_rhs = last then body else mark (line_of c.pc_rhs) body
    else before changes (block m last c.pc_rhs)
  in
  { c with pc_guard = guard; pc_rhs = rhs }

let structure_item (m : Ast_mapper.mapper) (item : structure_item) =
  match item.pstr_desc with
  | Pstr_type (_, declarations) when lines ->
      let printers =
        List.filter_map
          (fun d -> Option.map (fun (name, d) -> printer name d) (Hashtbl.find_opt types_at (key d.ptype_loc)))
          declarations
      in
      if printers = [] then [ item ]
      else
        let r = relocate item.pstr_loc.loc_end.pos_lnum in
        item :: r.structure r (Parse.implementation (Lexing.from_string ("let rec " ^ String.concat " and " printers)))
  | Pstr_value (flag, bindings) when lines ->
      (* The line goes in its own item, so that a value such as [] stays polymorphic. *)
      let eval e = Ast_helper.Str.eval ~loc:{ item.pstr_loc with loc_ghost = true } e in
      let values = List.filter (fun vb -> not (is_function vb.pvb_expr)) bindings in
      let starts = List.map (fun vb -> eval (code (line_of vb.pvb_expr) (Printf.sprintf "Interop.line %d" (line_of vb.pvb_expr)))) values in
      let bindings =
        List.map
          (fun vb ->
            { vb with pvb_expr = (if is_function vb.pvb_expr then m.expr m vb.pvb_expr else block m (line_of vb.pvb_expr) vb.pvb_expr) })
          bindings
      in
      let changes = List.concat_map (fun vb -> reports vb.pvb_pat) values in
      List.concat [ starts; [ { item with pstr_desc = Pstr_value (flag, bindings) } ]; List.map eval changes ]
  | Pstr_eval (e, attrs) when lines -> [ { item with pstr_desc = Pstr_eval (block m (-1) e, attrs) } ]
  | _ -> [ Ast_mapper.default_mapper.structure_item m item ]

let trace structure =
  let m = { Ast_mapper.default_mapper with expr; structure = (fun m s -> List.concat_map (structure_item m) s) } in
  m.structure m structure

let () =
  let source = In_channel.with_open_bin Sys.argv.(1) In_channel.input_all in
  let lexbuf = Lexing.from_string source in
  (* dune passes "./main.ml", and Interop looks for frames in "main.ml". *)
  let file = Filename.basename Sys.argv.(1) in
  Location.init lexbuf file;
  Location.input_name := file;
  Location.input_lexbuf := Some lexbuf;
  let mapper = { Ast_mapper.default_mapper with expr = keep_calls } in
  match mapper.structure mapper (Parse.implementation lexbuf) with
  | structure ->
      let structure = if lines || prints then trace structure else structure in
      set_binary_mode_out stdout true;
      output_string stdout Config.ast_impl_magic_number;
      output_value stdout file;
      output_value stdout structure
  | exception error ->
      Location.report_exception Format.err_formatter error;
      exit 2
