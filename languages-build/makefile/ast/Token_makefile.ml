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
(* Tokens of Makefiles, in the three dialects that share most of their
 * syntax: GNU make's Makefile, Plan 9 mk's mkfile, and tiny-build's
 * Buildfile (see ~/ix/tiny/TinyBuildSystem.mli).
 *
 * The tokens cover every byte of the file, spaces and newlines
 * included, so that a highlighter can render the file from its tokens
 * alone.
 *)

(*****************************************************************************)
(* Token type *)
(*****************************************************************************)

type token =
  | TComment of Tok.t (* # to the end of the line *)
  (* spaces and tabs, and a backslash-newline (a continuation line) *)
  | TSpace of Tok.t
  | TNewline of Tok.t
  | TWord of string * Tok.t
  (* $x, $@, $(x, ${x: the string is the variable's name (x, @). With
   * TVarOpen, the closing ) or } is a TClose later on the line. *)
  | TVar of string * Tok.t
  | TVarOpen of string * Tok.t
  | TOpen of Tok.t (* ( { *)
  | TClose of Tok.t (* ) } *)
  | TColon of Tok.t (* : :: *)
  | TAssign of Tok.t (* = := ::= ?= += != *)
  (* < <| , ; | *)
  | TPunct of string * Tok.t
  | TString of Tok.t (* '...' or "...", on one line *)
  | TBackquote of Tok.t (* mk's `{cmd} or `cmd` *)
  (* a piece of a recipe, or of a define's body, that is not a variable *)
  | TRecipeText of Tok.t
  | TEOF of Tok.t

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let info_of_tok = function
  | TComment ii
  | TSpace ii
  | TNewline ii
  | TWord (_, ii)
  | TVar (_, ii)
  | TVarOpen (_, ii)
  | TOpen ii
  | TClose ii
  | TColon ii
  | TAssign ii
  | TPunct (_, ii)
  | TString ii
  | TBackquote ii
  | TRecipeText ii
  | TEOF ii ->
      ii

let visitor_info_of_tok f = function
  | TComment ii -> TComment (f ii)
  | TSpace ii -> TSpace (f ii)
  | TNewline ii -> TNewline (f ii)
  | TWord (s, ii) -> TWord (s, f ii)
  | TVar (s, ii) -> TVar (s, f ii)
  | TVarOpen (s, ii) -> TVarOpen (s, f ii)
  | TOpen ii -> TOpen (f ii)
  | TClose ii -> TClose (f ii)
  | TColon ii -> TColon (f ii)
  | TAssign ii -> TAssign (f ii)
  | TPunct (s, ii) -> TPunct (s, f ii)
  | TString ii -> TString (f ii)
  | TBackquote ii -> TBackquote (f ii)
  | TRecipeText ii -> TRecipeText (f ii)
  | TEOF ii -> TEOF (f ii)

let is_eof = function
  | TEOF _ -> true
  | _ -> false

(* claude: spaces and comments, which do not change what a line is *)
let is_blank = function
  | TSpace _
  | TComment _
  | TNewline _
  | TEOF _ ->
      true
  | _ -> false
