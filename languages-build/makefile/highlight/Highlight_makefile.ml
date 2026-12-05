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
open Highlight_code
module T = Token_makefile
module A = AST_makefile
module E = Entity_code

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Syntax highlighter for Makefiles (GNU make, mk, tiny-build).
 *
 * A rule's targets are tagged as function definitions and the variables
 * being assigned as global definitions, so that codemap shows them as
 * the file's entities, as it shows the functions of a program. A
 * prerequisite that is a target of the same file is tagged as a use of
 * that target.
 *
 * Recipes are tagged as embedded code (sh or rc), except for the
 * variables in them, which are the Makefile's.
 *)

(*****************************************************************************)
(* Categories *)
(*****************************************************************************)

let def_target = Entity (E.Function, Def2 NoUse)
let use_target = Entity (E.Function, Use2 (PlaceLocal, UniqueDef, MultiUse))
let def_var = Entity (E.Global, Def2 NoUse)

(* not Entity (E.Global, Use2 _), which codemap draws bigger, as a use of
 * a global in a program is worth noticing; in a Makefile there are
 * variables everywhere *)
let use_var = Local Use

(* GNU make's $@ $< ..., and mk's (and tiny-build's) $target $stem ... *)
let automatic_vars = [
  "@"; "<"; "^"; "*"; "?"; "%"; "+"; "|";
  "target"; "stem"; "prereq"; "newprereq"; "alltarget"; "newmember";
  "nproc"; "pid";
  (* GNU make's own variables *)
  "MAKE"; "MAKEFLAGS"; "MAKECMDGOALS"; "MAKEFILE_LIST"; "CURDIR"; "MAKELEVEL";
]

(* GNU make's $(fun args) *)
let functions = [
  "subst"; "patsubst"; "strip"; "findstring"; "filter"; "filter-out";
  "sort"; "word"; "wordlist"; "words"; "firstword"; "lastword";
  "dir"; "notdir"; "suffix"; "basename"; "addsuffix"; "addprefix"; "join";
  "wildcard"; "realpath"; "abspath"; "error"; "warning"; "info"; "shell";
  "origin"; "flavor"; "foreach"; "if"; "or"; "and"; "call"; "eval";
  "file"; "value"; "let"; "intcmp";
]

let special_targets = [
  ".PHONY"; ".SUFFIXES"; ".DEFAULT"; ".PRECIOUS"; ".INTERMEDIATE";
  ".SECONDARY"; ".SECONDEXPANSION"; ".DELETE_ON_ERROR"; ".IGNORE";
  ".LOW_RESOLUTION_TIME"; ".SILENT"; ".EXPORT_ALL_VARIABLES";
  ".NOTPARALLEL"; ".ONESHELL"; ".POSIX"; ".NOTINTERMEDIATE";
]

let categ_of_var ~opening (name : string) : category =
  if List.mem name automatic_vars
     (* mk's $stem1 ... $stem9, for regular expression rules *)
     || (String.length name = 5 && String.sub name 0 4 = "stem")
  then Builtin
  else if opening && List.mem name functions then Builtin
  else use_var

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* the tokens of a line outside $(...), ${...} and (...), without spaces
 * and comments: what makes the line a rule or an assignment *)
let top_level (toks : T.token list) : T.token list =
  let depth = ref 0 in
  toks |> List.filter (fun t ->
    match t with
    | T.TVarOpen _ ->
        incr depth;
        !depth = 1
    | T.TOpen _ ->
        incr depth;
        false
    | T.TClose _ ->
        if !depth > 0 then decr depth;
        false
    | _ -> !depth = 0 && not (T.is_blank t))

(* splits a line at its first token satisfying f *)
let split_at f (xs : T.token list) =
  let rec aux acc = function
    | [] -> (List.rev acc, None, [])
    | x :: xs when f x -> (List.rev acc, Some x, xs)
    | x :: xs -> aux (x :: acc) xs
  in
  aux [] xs

let is_colon = function
  | T.TColon _ -> true
  | _ -> false

let is_assign = function
  | T.TAssign _ -> true
  | _ -> false

let tok_end (ii : Tok.t) = Tok.bytepos_of_tok ii + String.length (Tok.content_of_tok ii)

(* mk's attributes are letters right between two colons, as in all:V: *)
let is_mk_attribute (colon : Tok.t) (s : string) (ii : Tok.t) (colon2 : Tok.t) =
  s <> ""
  && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false) s
  && tok_end colon = Tok.bytepos_of_tok ii
  && tok_end ii = Tok.bytepos_of_tok colon2

(* the words of a line that are whole words, not a piece of one next to
 * a variable, as /%. in mk's $L/%.$O: only those are entities *)
let whole_words (toks : T.token list) : Tok.t list =
  let separator = function
    | None -> true
    | Some (T.TSpace _ | T.TNewline _ | T.TEOF _ | T.TComment _
           | T.TColon _ | T.TAssign _ | T.TPunct _) -> true
    | Some _ -> false
  in
  let rec aux prev = function
    | [] -> []
    | (T.TWord (_, ii) as t) :: xs ->
        let next = match xs with x :: _ -> Some x | [] -> None in
        if separator prev && separator next then ii :: aux (Some t) xs
        else aux (Some t) xs
    | t :: xs -> aux (Some t) xs
  in
  aux None toks

(*****************************************************************************)
(* Comments *)
(*****************************************************************************)

(* a comment alone on its line *)
let comment_of_line (line : A.line) : Tok.t option =
  match line.toks |> List.filter (function
          | T.TSpace _ | T.TNewline _ | T.TEOF _ -> false
          | _ -> true) with
  | [ T.TComment ii ] -> Some ii
  | _ -> None

(* ####...#### or #=====..., a line drawn across *)
let is_estet_comment (s : string) =
  let s = String.trim s in
  String.length s >= 10
  && String.for_all (function '#' | '=' | '-' | '*' | '/' -> true | _ -> false) s

(*****************************************************************************)
(* Visitor *)
(*****************************************************************************)

(* what is tagged the same in every kind of line: comments, strings,
 * variables, and the ) or } that closes a $( or ${ *)
let visit_tokens ~tag (line : A.line) =
  let stack = ref [] in
  line.toks |> List.iter (fun t ->
    match t with
    | T.TComment ii -> tag ii Comment
    | T.TString ii -> tag ii String
    | T.TBackquote ii
    | T.TRecipeText ii ->
        tag ii EmbededCode
    | T.TVar (s, ii) -> tag ii (categ_of_var ~opening:false s)
    | T.TVarOpen (s, ii) ->
        let categ = categ_of_var ~opening:true s in
        tag ii categ;
        Stack_.push (Some categ) stack
    | T.TOpen _ -> Stack_.push None stack
    | T.TClose ii -> (
        match !stack with
        | Some categ :: xs ->
            tag ii categ;
            stack := xs
        | None :: xs -> stack := xs
        (* a ) of the shell, as in rc's if(...) *)
        | [] -> if line.kind = A.Recipe then tag ii EmbededCode)
    (* inside a ${X:%.c=%.o} *)
    | T.TColon ii
    | T.TAssign ii
      when !stack <> [] ->
        tag ii Punctuation
    | _ -> ())

let visit_assignment ~tag (top : T.token list) =
  let lhs, assign, _rhs = split_at is_assign top in
  lhs |> List.iter (function
    | T.TWord (_, ii) -> tag ii def_var
    | _ -> ());
  assign |> Option.iter (function
    | T.TAssign ii -> tag ii Operator
    | _ -> ())

let visit_rule ~tag ~targets ~whole (top : T.token list) =
  let lhs, colon, rhs = split_at is_colon top in
  lhs |> List.iter (function
    | T.TWord (s, ii) ->
        tag ii
          (if List.mem s special_targets then Keyword
           else if List.memq ii whole then def_target
           else use_target)
    | _ -> ());
  match colon with
  | Some (T.TColon colon_ii) ->
      tag colon_ii Punctuation;
      let rhs =
        match rhs with
        (* mk's targets:attributes:prerequisites *)
        | T.TWord (s, ii) :: T.TColon colon2 :: rest
          when is_mk_attribute colon_ii s ii colon2 ->
            tag ii Attribute;
            tag colon2 Punctuation;
            rest
        | _ -> rhs
      in
      if List.exists is_assign rhs then
        (* GNU make's target-specific variable, as in foo: CFLAGS += -g *)
        visit_assignment ~tag rhs
      else
        let in_recipe = ref false in
        rhs |> List.iter (function
          (* GNU make's inline recipe, after a ; *)
          | T.TPunct (";", ii) ->
              tag ii Punctuation;
              in_recipe := true
          | T.TWord (_, ii) when !in_recipe -> tag ii EmbededCode
          | T.TWord (s, ii) when Hashtbl.mem targets s -> tag ii use_target
          (* GNU make's static pattern rule, and its order-only | *)
          | T.TColon ii
          | T.TPunct ("|", ii) ->
              tag ii Punctuation
          | _ -> ())
  | _ -> ()

let visit_directive ~tag (w : string) (top : T.token list) =
  match top with
  | T.TWord (_, ii) :: rest -> (
      match w with
      | "include" | "-include" | "sinclude" ->
          tag ii Include;
          rest |> List.iter (function
            | T.TWord (_, ii) -> tag ii IncludeFilePath
            | _ -> ())
      | "define" | "undefine" | "endef" ->
          tag ii Define;
          visit_assignment ~tag (match rest with
            | (T.TWord _ as name) :: rest -> name :: rest
            | _ -> [])
      | "ifeq" | "ifneq" | "ifdef" | "ifndef" | "else" | "endif" ->
          tag ii KeywordConditional;
          rest |> List.iter (function
            (* else ifeq ... *)
            | T.TWord (("ifeq" | "ifneq" | "ifdef" | "ifndef"), ii) ->
                tag ii KeywordConditional
            | T.TWord (_, ii) when w = "ifdef" || w = "ifndef" ->
                tag ii use_var
            | T.TPunct (",", ii) -> tag ii Punctuation
            | _ -> ())
      (* export, unexport, override, private, vpath *)
      | _ ->
          tag ii Keyword;
          if List.exists is_assign rest then visit_assignment ~tag rest
          else if w <> "vpath" then
            rest |> List.iter (function
              | T.TWord (_, ii) -> tag ii use_var
              | _ -> ()))
  | _ -> ()

let visit_line ~tag ~targets (line : A.line) =
  visit_tokens ~tag line;
  let top = top_level line.toks in
  match line.kind with
  | A.Rule -> visit_rule ~tag ~targets ~whole:(whole_words line.toks) top
  | A.Assignment -> visit_assignment ~tag top
  | A.Directive w -> visit_directive ~tag w top
  | A.MkInclude ->
      top |> List.iter (function
        | T.TPunct (_, ii) -> tag ii Include
        | T.TWord (_, ii) -> tag ii IncludeFilePath
        | _ -> ())
  | A.Recipe
  | A.DefineBody
  | A.Other ->
      ()

(* the comments drawn across, and the titles between two of them *)
let visit_comments ~tag (lines : A.line array) =
  let estet i =
    i >= 0 && i < Array.length lines
    && (match comment_of_line lines.(i) with
       | Some ii -> is_estet_comment (Tok.content_of_tok ii)
       | None -> false)
  in
  lines |> Array.iteri (fun i line ->
    comment_of_line line |> Option.iter (fun ii ->
      if estet i then tag ii CommentEstet
      else if estet (i - 1) && estet (i + 1) then tag ii CommentSection0))

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let visit_program ~tag_hook _prefs _file ((ast : A.program), _toks) =
  let tag ii categ = tag_hook ii categ in
  (* the file's targets, for the prerequisites that are one of them *)
  let targets = Hashtbl.create 101 in
  ast |> List.iter (fun (line : A.line) ->
    if line.kind = A.Rule then
      let lhs, _, _ = split_at is_colon (top_level line.toks) in
      let whole = whole_words line.toks in
      lhs |> List.iter (function
        | T.TWord (s, ii) when List.memq ii whole ->
            Hashtbl.replace targets s ()
        | _ -> ()));
  ast |> List.iter (visit_line ~tag ~targets);
  visit_comments ~tag (Array.of_list ast)
