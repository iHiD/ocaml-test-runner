(* OCaml turns the last call in a function into a jump, and the function then
   has no frame on the stack for Interop to read the caller's line from. This
   rewrites main.ml before it is compiled, so that every call returns to the
   function that made it. *)

let keep = Ast_helper.Exp.ident (Location.mknoloc (Parse.longident (Lexing.from_string "Interop.keep")))

let expr mapper expression =
  let expression = Ast_mapper.default_mapper.expr mapper expression in
  match expression.Parsetree.pexp_desc with
  | Pexp_apply _ ->
      let loc = { expression.pexp_loc with loc_ghost = true } in
      Ast_helper.Exp.apply ~loc keep [ (Nolabel, expression) ]
  | _ -> expression

let () =
  let source = In_channel.with_open_bin Sys.argv.(1) In_channel.input_all in
  let lexbuf = Lexing.from_string source in
  (* dune passes "./main.ml", and Interop looks for frames in "main.ml". *)
  let file = Filename.basename Sys.argv.(1) in
  Location.init lexbuf file;
  Location.input_name := file;
  Location.input_lexbuf := Some lexbuf;
  let mapper = { Ast_mapper.default_mapper with expr } in
  match mapper.structure mapper (Parse.implementation lexbuf) with
  | structure ->
      set_binary_mode_out stdout true;
      output_string stdout Config.ast_impl_magic_number;
      output_value stdout file;
      output_value stdout structure
  | exception error ->
      Location.report_exception Format.err_formatter error;
      exit 2
