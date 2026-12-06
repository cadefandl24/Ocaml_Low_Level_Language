(* Name: Cade Fandl
*  Major: Computer Science
*  Due Date: April 27, 2026
*  Course: CPSC-310
*  Proffesor: Schwesinger
*  Project:  #5
*  This file holds the parser implementation.
*  It converts a list of tokens into an ast using recursion
*  by parsing expressions and statements using the CFG
*  This file was provided to the student by Dr. Schwesinger.
*  File Name: parser.ml *)
open Ast
open Token

(* Parsing helpers (you do not need to modify these) *)

(* Return types for parse_stmt and parse_expr *)
type stmt_result = token list * stmt
type expr_result = token list * expr

let string_of_list (f : 'a -> string) (l : 'a list) : string =
  "[" ^ (String.concat ", " @@ List.map f l) ^ "]"

(* Return the next token in the token list, throwing an error if the list is
   empty *)
let lookahead (toks : token list) : token =
  match toks with
  | [] -> raise (InvalidInputException "No more tokens")
  | h :: _ -> h

(* Matches the next token in the list, throwing an error if it doesn't match
   the given token *)
let match_token (toks : token list) (tok : token) : token list =
  match toks with
  | [] -> raise (InvalidInputException (string_of_token tok))
  | h :: t when h = tok -> t
  | h :: _ ->
      raise
        (InvalidInputException
           (Printf.sprintf "Expected %s from input %s, got %s"
              (string_of_token tok)
              (string_of_list string_of_token toks)
              (string_of_token h)))

(* Parsing (TODO: implement your code below) *)

let rec parse_expr toks : expr_result =
  let rec parse_or ts =
    let t1, a1 = parse_and ts in
    match lookahead t1 with
    | Tok_Or ->
        let m1 = match_token t1 Tok_Or in
        let t2, a2 = parse_or m1 in
        (t2, Or (a1, a2))
    | _ -> (t1, a1)
  and parse_and ts =
    let t1, a1 = parse_equality ts in
    match lookahead t1 with
    | Tok_And ->
        let m1 = match_token t1 Tok_And in
        let t2, a2 = parse_and m1 in
        (t2, And (a1, a2))
    | _ -> (t1, a1)
  and parse_equality ts =
    let t1, a1 = parse_relational ts in
    match lookahead t1 with
    | Tok_Equal ->
        let m1 = match_token t1 Tok_Equal in
        let t2, a2 = parse_equality m1 in
        (t2, Equal (a1, a2))
    | Tok_NotEqual ->
        let m1 = match_token t1 Tok_NotEqual in
        let t2, a2 = parse_equality m1 in
        (t2, NotEqual (a1, a2))
    | _ -> (t1, a1)
  and parse_relational ts =
    let t1, a1 = parse_additive ts in
    match lookahead t1 with
    | Tok_Less ->
        let m1 = match_token t1 Tok_Less in
        let t2, a2 = parse_relational m1 in
        (t2, Less (a1, a2))
    | Tok_LessEqual ->
        let m1 = match_token t1 Tok_LessEqual in
        let t2, a2 = parse_relational m1 in
        (t2, LessEqual (a1, a2))
    | Tok_Greater ->
        let m1 = match_token t1 Tok_Greater in
        let t2, a2 = parse_relational m1 in
        (t2, Greater (a1, a2))
    | Tok_GreaterEqual ->
        let m1 = match_token t1 Tok_GreaterEqual in
        let t2, a2 = parse_relational m1 in
        (t2, GreaterEqual (a1, a2))
    | _ -> (t1, a1)
  and parse_additive ts =
    let t1, a1 = parse_multiplicative ts in
    match lookahead t1 with
    | Tok_Add ->
        let m1 = match_token t1 Tok_Add in
        let t2, a2 = parse_additive m1 in
        (t2, Add (a1, a2))
    | Tok_Sub ->
        let m1 = match_token t1 Tok_Sub in
        let t2, a2 = parse_additive m1 in
        (t2, Sub (a1, a2))
    | _ -> (t1, a1)
  and parse_multiplicative ts =
    let t1, a1 = parse_power ts in
    match lookahead t1 with
    | Tok_Mult ->
        let m1 = match_token t1 Tok_Mult in
        let t2, a2 = parse_multiplicative m1 in
        (t2, Mult (a1, a2))
    | Tok_Div ->
        let m1 = match_token t1 Tok_Div in
        let t2, a2 = parse_multiplicative m1 in
        (t2, Div (a1, a2))
    | _ -> (t1, a1)
  and parse_power ts =
    let t1, a1 = parse_unary ts in
    match lookahead t1 with
    | Tok_Pow ->
        let m1 = match_token t1 Tok_Pow in
        let t2, a2 = parse_multiplicative m1 in
        (t2, Pow (a1, a2))
    | _ -> (t1, a1)
  and parse_unary ts =
    match lookahead ts with
    | Tok_Not ->
        let m1 = match_token ts Tok_Not in
        let t1, a1 = parse_unary m1 in
        (t1, Not a1)
    | _ -> parse_primary ts
  and parse_primary ts =
    match lookahead ts with
    | Tok_Int i ->
        let m1 = match_token ts (Tok_Int i) in
        (m1, Int i)
    | Tok_Bool b ->
        let m1 = match_token ts (Tok_Bool b) in
        (m1, Bool b)
    | Tok_ID id ->
        let m1 = match_token ts (Tok_ID id) in
        (m1, ID id)
    | Tok_LParen ->
        let m1 = match_token ts Tok_LParen in
        let t1, a1 = parse_expr m1 in
        let m2 = match_token t1 Tok_RParen in
        (m2, a1)
    | _ -> raise (InvalidInputException "parse expression")
  in
  parse_or toks

let rec parse_stmt toks : stmt_result =
  let rec parse_declare ts =
    match lookahead ts with
    | Tok_Int_Type ->
        let m1 = match_token ts Tok_Int_Type in
        let id =
          match lookahead m1 with
          | Tok_ID id -> id
          | _ -> raise (InvalidInputException "parse declare int")
        in
        let m2 = match_token m1 (Tok_ID id) in
        let m3 = match_token m2 Tok_Semi in
        (m3, Declare (Int_Type, id))
    | Tok_Bool_Type ->
        let m1 = match_token ts Tok_Bool_Type in
        let id =
          match lookahead m1 with
          | Tok_ID id -> id
          | _ -> raise (InvalidInputException "parse declare bool")
        in
        let m2 = match_token m1 (Tok_ID id) in
        let m3 = match_token m2 Tok_Semi in
        (m3, Declare (Bool_Type, id))
    | _ -> raise (InvalidInputException "parse declare invalid")
  and parse_assign ts =
    let id =
      match lookahead ts with
      | Tok_ID id -> id
      | _ -> raise (InvalidInputException "parse assign")
    in
    let m1 = match_token ts (Tok_ID id) in
    let m2 = match_token m1 Tok_Assign in
    let t1, a1 = parse_expr m2 in
    let m3 = match_token t1 Tok_Semi in
    (m3, Assign (id, a1))
  and parse_print ts =
    let m1 = match_token ts Tok_Print in
    let m2 = match_token m1 Tok_LParen in
    let t1, a1 = parse_expr m2 in
    let m3 = match_token t1 Tok_RParen in
    let m4 = match_token m3 Tok_Semi in
    (m4, Print a1)
  and parse_if ts =
    let m1 = match_token ts Tok_If in
    let m2 = match_token m1 Tok_LParen in
    let t1, a1 = parse_expr m2 in
    let m3 = match_token t1 Tok_RParen in
    let m4 = match_token m3 Tok_LBrace in
    let t2, a2 = parse_stmt m4 in
    let m5 = match_token t2 Tok_RBrace in
    match lookahead m5 with
    | Tok_Else ->
        let m6 = match_token m5 Tok_Else in
        let m7 = match_token m6 Tok_LBrace in
        let t3, a3 = parse_stmt m7 in
        let m8 = match_token t3 Tok_RBrace in
        (m8, If (a1, a2, a3))
    | _ ->
        let m5 = match_token t2 Tok_RBrace in
        (m5, If (a1, a2, NoOp))
  and parse_for ts =
    let m1 = match_token ts Tok_For in
    let m2 = match_token m1 Tok_LParen in
    let id =
      match lookahead m2 with
      | Tok_ID id -> id
      | _ -> raise (InvalidInputException "parse assign")
    in
    let m3 = match_token m2 (Tok_ID id) in
    let m4 = match_token m3 Tok_From in
    let t1, a1 = parse_expr m4 in
    let m5 = match_token t1 Tok_To in
    let t2, a2 = parse_expr m5 in
    let m6 = match_token t2 Tok_RParen in
    let m7 = match_token m6 Tok_LBrace in
    let t3, a3 = parse_stmt m7 in
    let m6 = match_token t3 Tok_RBrace in
    (m6, For (id, a1, a2, a3))
  and parse_while ts =
    let m1 = match_token ts Tok_While in
    let m2 = match_token m1 Tok_LParen in
    let t1, a1 = parse_expr m2 in
    let m3 = match_token t1 Tok_RParen in
    let m4 = match_token m3 Tok_LBrace in
    let t2, a2 = parse_stmt m4 in
    let m5 = match_token t2 Tok_RBrace in
    (m5, While (a1, a2))
  in
  match lookahead toks with
  | Tok_Int_Type | Tok_Bool_Type ->
      let t1, a1 = parse_declare toks in
      let t2, a2 = parse_stmt t1 in
      (t2, Seq (a1, a2))
  | Tok_ID id ->
      let t1, a1 = parse_assign toks in
      let t2, a2 = parse_stmt t1 in
      (t2, Seq (a1, a2))
  | Tok_Print ->
      let t1, a1 = parse_print toks in
      let t2, a2 = parse_stmt t1 in
      (t2, Seq (a1, a2))
  | Tok_If ->
      let t1, a1 = parse_if toks in
      let t2, a2 = parse_stmt t1 in
      (t2, Seq (a1, a2))
  | Tok_For ->
      let t1, a1 = parse_for toks in
      let t2, a2 = parse_stmt t1 in
      (t2, Seq (a1, a2))
  | Tok_While ->
      let t1, a1 = parse_while toks in
      let t2, a2 = parse_stmt t1 in
      (t2, Seq (a1, a2))
  | _ -> (toks, NoOp)

let parse_prog toks : stmt =
  let t, a = parse_stmt toks in
  let _ = match_token t EOF in
  a
