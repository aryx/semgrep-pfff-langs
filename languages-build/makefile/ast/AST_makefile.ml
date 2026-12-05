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

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* A light AST for Makefiles (GNU make, mk, tiny-build): the file as a
 * list of logical lines (continuation lines joined), each one classified.
 *
 * That is enough for highlighting: what a word is (a target, a variable
 * being defined, a prerequisite, a file to include) depends only on its
 * line's kind and on its place in the line, before or after the line's
 * first colon or assignment.
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

type kind =
  (* targets: prerequisites (or mk's targets:attributes:prerequisites) *)
  | Rule
  (* VAR = words, and :=, ?=, += ... *)
  | Assignment
  (* include, ifeq, else, endif, define, export ... (GNU make) *)
  | Directive of string
  (* mk's and tiny-build's <file and <|cmd *)
  | MkInclude
  (* a line of a rule's recipe, which a shell runs (sh or rc) *)
  | Recipe
  (* a line in a GNU make define ... endef *)
  | DefineBody
  (* blank lines, comments alone, and what is none of the above *)
  | Other

type line = {
  kind : kind;
  (* the tokens of the line, its final newline included *)
  toks : Token_makefile.token list;
}

type program = line list
