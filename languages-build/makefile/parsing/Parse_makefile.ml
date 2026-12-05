(* Claude Code
 *
 * Copyright (C) 2026 Yoann Padioleau
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file license.txt.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * license.txt for more details.
 *)
module T = Token_makefile
module A = AST_makefile

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Parser of Makefiles (GNU make, mk, tiny-build) into a list of
 * classified logical lines (see AST_makefile).
 *
 * Whether a line is a recipe depends on the lines before it: an indented
 * line is a recipe when it follows a rule (or the rule's other recipe
 * lines, blank lines, comments, or GNU make's conditionals). So the
 * parser lexes one logical line at a time, with the lexer's entry point
 * for what the line is, and then classifies the line from its tokens.
 *
 * Recipes start with a tab in GNU make, and with a tab or spaces in mk;
 * both are accepted here.
 *
 * The parser never fails, as a highlighter must render any file.
 *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* GNU make's directives (mk has only <file and <|cmd) *)
let directives = [
  "include"; "-include"; "sinclude";
  "ifeq"; "ifneq"; "ifdef"; "ifndef"; "else"; "endif";
  "define"; "endef"; "undefine";
  "export"; "unexport"; "override"; "private"; "vpath";
]

let conditionals = ["ifeq"; "ifneq"; "ifdef"; "ifndef"; "else"; "endif"]

(* the kind of a line that is neither a recipe nor in a define *)
let kind_of_line (toks : T.token list) : A.kind =
  let significant = toks |> List.filter (fun t -> not (T.is_blank t)) in
  match significant with
  | [] -> A.Other
  | T.TPunct (("<" | "<|"), _) :: _ -> A.MkInclude
  (* export: or export = is a rule or a variable named export *)
  | T.TWord (w, _) :: rest
    when List.mem w directives
         && (match rest with
            | (T.TColon _ | T.TAssign _) :: _ -> false
            | _ -> true) ->
      A.Directive w
  | _ ->
      (* the line's first colon or assignment, outside $(...) and ${...}
       * (as in mk's ${X:%.c=%.o}) *)
      let rec aux depth = function
        | [] -> A.Other
        | (T.TVarOpen _ | T.TOpen _) :: xs -> aux (depth + 1) xs
        | T.TClose _ :: xs -> aux (max 0 (depth - 1)) xs
        | T.TColon _ :: _ when depth = 0 -> A.Rule
        | T.TAssign _ :: _ when depth = 0 -> A.Assignment
        | _ :: xs -> aux depth xs
      in
      aux 0 significant

(*****************************************************************************)
(* Tokenizing in lines *)
(*****************************************************************************)

type mode = Normal | InRecipe | InDefine

let lines_of_string (file : Fpath.t) (content : string) : A.program =
  let lexbuf = Lexing.from_string content in
  lexbuf.Lexing.lex_curr_p <-
    { lexbuf.Lexing.lex_curr_p with Lexing.pos_fname = Fpath.to_string file };
  let peek () =
    let i = lexbuf.Lexing.lex_curr_pos in
    if i < String.length content then Some content.[i] else None
  in
  let in_rule = ref false in
  let in_define = ref false in
  let lines = ref [] in
  let rec next_line () =
    let mode =
      if !in_define then InDefine
      else
        match peek () with
        | Some (' ' | '\t') when !in_rule -> InRecipe
        | _ -> Normal
    in
    let lex =
      match mode with
      | Normal -> Lexer_makefile.token
      | InRecipe -> Lexer_makefile.recipe
      | InDefine -> Lexer_makefile.define_line
    in
    let rec loop acc =
      match lex lexbuf with
      | T.TNewline _ as t -> (List.rev (t :: acc), false)
      | T.TEOF _ as t -> (List.rev (t :: acc), true)
      | t -> loop (t :: acc)
    in
    let toks, eof = loop [] in
    let kind =
      match mode with
      | InRecipe -> A.Recipe
      | InDefine -> (
          match toks with
          | T.TWord ("endef", _) :: _ ->
              in_define := false;
              A.Directive "endef"
          | _ -> A.DefineBody)
      | Normal ->
          let kind = kind_of_line toks in
          (match kind with
          | A.Rule -> in_rule := true
          | A.Directive "define" ->
              in_rule := false;
              in_define := true
          (* a conditional can be in the middle of a recipe *)
          | A.Directive w when List.mem w conditionals -> ()
          (* nor do blank lines and comments end a rule *)
          | A.Other when List.for_all T.is_blank toks -> ()
          | _ -> in_rule := false);
          kind
    in
    Stack_.push { A.kind; toks } lines;
    if not eof then next_line ()
  in
  next_line ();
  List.rev !lines

(* claude: fill in line/col from bytepos using the file's line table *)
let fix_locations (file : Fpath.t) (program : A.program) : A.program =
  let table = Pos.full_converters_large file in
  let fix = T.visitor_info_of_tok (fun tok ->
    Tok.fix_location (Tok.complete_location file table) tok)
  in
  program |> List.map (fun (line : A.line) ->
    { line with toks = List.map fix line.toks })

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let parse (file : Fpath.t) : (A.program, T.token) Parsing_result.t =
  let content = UFile.read_file file in
  let ast = lines_of_string file content |> fix_locations file in
  let tokens = ast |> List.concat_map (fun (line : A.line) -> line.toks) in
  { Parsing_result.ast; tokens; stat = Parsing_stat.correct_stat file }
