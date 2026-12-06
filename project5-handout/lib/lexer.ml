(* Name: Cade Fandl
*  Major: Computer Science
*  Due Date: April 27, 2026
*  Course: CPSC-310
*  Proffesor: Schwesinger
*  Project:  #5
*  Description: This file is an implementation of a low-level C type lexer.
*  It will take in a string and turn that string into tokens using functional programming.
*  This file was provided to the student by Dr. Schwesinger.
*  File Name: lexer.ml *)
open Token

let tokenize (input : string) : token list =
  let re_whitespace = Str.regexp "[ \t\n\r]+" in
  let re_int = Str.regexp "-?[0-9]+" in
  let re_id = Str.regexp "[a-zA-Z][a-zA-Z0-9]*" in
  let re_sub = Str.regexp "-" in
  let re_add = Str.regexp "+" in
  let re_mult = Str.regexp "*" in
  let re_div = Str.regexp "/" in
  let re_pow = Str.regexp "\\^" in
  let re_semi = Str.regexp ";" in
  let re_assign = Str.regexp "=" in
  let re_lparen = Str.regexp "(" in
  let re_rparen = Str.regexp ")" in
  let re_lbrace = Str.regexp "{" in
  let re_rbrace = Str.regexp "}" in
  let re_not = Str.regexp "!" in
  let re_lt = Str.regexp "<" in
  let re_gt = Str.regexp ">" in
  let re_neq = Str.regexp "!=" in
  let re_leq = Str.regexp "<=" in
  let re_eq = Str.regexp "==" in
  let re_geq = Str.regexp ">=" in
  let re_or = Str.regexp "||" in
  let re_and = Str.regexp "&&" in

  let rec aux pos s =
    if pos >= String.length s then [ EOF ]
    else if Str.string_match re_whitespace s pos then
      let token = Str.matched_string s in
      aux (pos + String.length token) s
    else if Str.string_match re_id s pos then
      let token = Str.matched_string s in
      let offset = String.length token in
      match token with
      | "false" -> Tok_Bool false :: aux (pos + offset) s
      | "true" -> Tok_Bool true :: aux (pos + offset) s
      | "for" -> Tok_For :: aux (pos + offset) s
      | "from" -> Tok_From :: aux (pos + offset) s
      | "to" -> Tok_To :: aux (pos + offset) s
      | "while" -> Tok_While :: aux (pos + offset) s
      | "int" -> Tok_Int_Type :: aux (pos + offset) s
      | "bool" -> Tok_Bool_Type :: aux (pos + offset) s
      | "print" -> Tok_Print :: aux (pos + offset) s
      | "if" -> Tok_If :: aux (pos + offset) s
      | "else" -> Tok_Else :: aux (pos + offset) s
      | _ -> Tok_ID token :: aux (pos + offset) s
    else if Str.string_match re_int s pos then
      let token = Str.matched_string s in
      let offset = String.length token in
      Tok_Int (int_of_string token) :: aux (pos + offset) s
    else if Str.string_match re_and s pos then Tok_And :: aux (pos + 2) s
    else if Str.string_match re_eq s pos then Tok_Equal :: aux (pos + 2) s
    else if Str.string_match re_geq s pos then
      Tok_GreaterEqual :: aux (pos + 2) s
    else if Str.string_match re_leq s pos then Tok_LessEqual :: aux (pos + 2) s
    else if Str.string_match re_neq s pos then Tok_NotEqual :: aux (pos + 2) s
    else if Str.string_match re_or s pos then Tok_Or :: aux (pos + 2) s
    else if Str.string_match re_sub s pos then Tok_Sub :: aux (pos + 1) s
    else if Str.string_match re_add s pos then Tok_Add :: aux (pos + 1) s
    else if Str.string_match re_mult s pos then Tok_Mult :: aux (pos + 1) s
    else if Str.string_match re_div s pos then Tok_Div :: aux (pos + 1) s
    else if Str.string_match re_pow s pos then Tok_Pow :: aux (pos + 1) s
    else if Str.string_match re_semi s pos then Tok_Semi :: aux (pos + 1) s
    else if Str.string_match re_assign s pos then Tok_Assign :: aux (pos + 1) s
    else if Str.string_match re_lparen s pos then Tok_LParen :: aux (pos + 1) s
    else if Str.string_match re_rparen s pos then Tok_RParen :: aux (pos + 1) s
    else if Str.string_match re_lbrace s pos then Tok_LBrace :: aux (pos + 1) s
    else if Str.string_match re_rbrace s pos then Tok_RBrace :: aux (pos + 1) s
    else if Str.string_match re_not s pos then Tok_Not :: aux (pos + 1) s
    else if Str.string_match re_lt s pos then Tok_Less :: aux (pos + 1) s
    else if Str.string_match re_gt s pos then Tok_Greater :: aux (pos + 1) s
    else raise (InvalidInputException "invalid token")
  in
  aux 0 input

