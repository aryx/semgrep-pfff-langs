{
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
open Token_makefile

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Lexer for Makefiles (GNU make, mk, tiny-build).
 *
 * The lexer has no state of its own: Parse_makefile knows whether a line
 * is a recipe (or a define's body) and calls the right entry point,
 * token, recipe or define_line.
 *
 * It never fails: every character, even an unexpected one, makes a
 * token, as a highlighter must render any file. The line and column of
 * the tokens are computed afterwards from their byte position.
 *
 * $ML is the variable ML, as in mk and tiny-build. In GNU make it is
 * $(M) followed by L, but GNU makefiles write $(ML) anyway.
 *)

let tokinfo = Tok.tok_of_lexbuf
}

(*****************************************************************************)
(* Regexps aliases *)
(*****************************************************************************)
let space = [' ' '\t' '\r']
(* a name in $(...) or ${...}, as in $(filter-out ...) or ${foo.bar} *)
let ident = ['a'-'z' 'A'-'Z' '0'-'9' '_' '.' '-']+
(* a name after a bare $, which ends before a dot, as in $stem.ml *)
let bare_ident = ['a'-'z' 'A'-'Z' '0'-'9' '_']+
(* ? + ! are not in words, for X?=1 X+=1 X!=cmd; they are words alone *)
let wordchar = [^ ' ' '\t' '\r' '\n' '#' '$' ':' '=' '(' ')' '{' '}'
                  '\'' '"' '`' '\\' '<' '|' ';' ',' '?' '+' '!']

(*****************************************************************************)
(* Rule token: outside recipes *)
(*****************************************************************************)
rule token = parse
  | space+ { TSpace (tokinfo lexbuf) }
  | '\\' '\r'? '\n' { TSpace (tokinfo lexbuf) }
  | '\n' { TNewline (tokinfo lexbuf) }
  | '#' [^ '\n']* { TComment (tokinfo lexbuf) }

  | "::=" | ":=" | "?=" | "+=" | "!=" | "=" { TAssign (tokinfo lexbuf) }
  | "::" | ":" { TColon (tokinfo lexbuf) }

  | '$' ['(' '{'] (ident as s) { TVarOpen (s, tokinfo lexbuf) }
  | '$' ['(' '{'] { TVarOpen ("", tokinfo lexbuf) }
  | '$' (bare_ident as s) { TVar (s, tokinfo lexbuf) }
  | "$$" { TWord ("$$", tokinfo lexbuf) }
  | '$' ([^ '\n'] as c) { TVar (String.make 1 c, tokinfo lexbuf) }
  | '$' { TWord ("$", tokinfo lexbuf) }

  | ['(' '{'] { TOpen (tokinfo lexbuf) }
  | [')' '}'] { TClose (tokinfo lexbuf) }
  | "<|" | ['<' '|' ',' ';'] { TPunct (Lexing.lexeme lexbuf, tokinfo lexbuf) }

  (* on one line; an unclosed quote ends with the line *)
  | '\'' [^ '\'' '\n']* '\''? { TString (tokinfo lexbuf) }
  | '"' [^ '"' '\n']* '"'? { TString (tokinfo lexbuf) }
  | "`{" [^ '}' '\n']* '}'? { TBackquote (tokinfo lexbuf) }
  | '`' [^ '`' '\n']* '`'? { TBackquote (tokinfo lexbuf) }

  | '\\' [^ '\n']? { TWord (Lexing.lexeme lexbuf, tokinfo lexbuf) }
  | ['?' '+' '!'] { TWord (Lexing.lexeme lexbuf, tokinfo lexbuf) }
  | wordchar+ { TWord (Lexing.lexeme lexbuf, tokinfo lexbuf) }

  | eof { TEOF (tokinfo lexbuf) }
  | _ { TWord (Lexing.lexeme lexbuf, tokinfo lexbuf) }

(*****************************************************************************)
(* Rule recipe: a line of a recipe, for sh or rc *)
(*****************************************************************************)
and recipe = parse
  | space+ { TSpace (tokinfo lexbuf) }
  (* a continuation line is still the recipe's *)
  | '\\' '\r'? '\n' { TSpace (tokinfo lexbuf) }
  | '\n' { TNewline (tokinfo lexbuf) }
  | '#' [^ '\n']* { TComment (tokinfo lexbuf) }

  | '$' ['(' '{'] (ident as s) { TVarOpen (s, tokinfo lexbuf) }
  | '$' ['(' '{'] { TVarOpen ("", tokinfo lexbuf) }
  (* rc's $#x, the count of x's words *)
  | '$' '#'? (bare_ident as s) { TVar (s, tokinfo lexbuf) }
  (* GNU make's $$, a $ for the shell *)
  | "$$" bare_ident? { TRecipeText (tokinfo lexbuf) }
  | '$' ([^ '\n'] as c) { TVar (String.make 1 c, tokinfo lexbuf) }
  | '$' { TRecipeText (tokinfo lexbuf) }

  | [')' '}'] { TClose (tokinfo lexbuf) }
  | '\'' [^ '\'' '\n']* '\''? { TString (tokinfo lexbuf) }
  | '"' [^ '"' '\n']* '"'? { TString (tokinfo lexbuf) }

  | [^ ' ' '\t' '\r' '\n' '\\' '$' '\'' '"' '#' ')' '}']+
      { TRecipeText (tokinfo lexbuf) }
  | eof { TEOF (tokinfo lexbuf) }
  | _ { TRecipeText (tokinfo lexbuf) }

(*****************************************************************************)
(* Rule define_line: a line in GNU make's define ... endef *)
(*****************************************************************************)
and define_line = parse
  (* the whole line, a comment after endef included *)
  | space* "endef" (space [^ '\n']*)? { TWord ("endef", tokinfo lexbuf) }
  | [^ '\n']+ { TRecipeText (tokinfo lexbuf) }
  | '\n' { TNewline (tokinfo lexbuf) }
  | eof { TEOF (tokinfo lexbuf) }
