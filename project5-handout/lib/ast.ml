(* Name: Cade Fandl
*  Major: Computer Science
*  Due Date: April 27, 2026
*  Course: CPSC-310
*  Proffesor: Schwesinger
*  Project:  #5
*  Description: This file holds the ast tree implementation.
*  With different types and functions that are required to complete 
*  the project. This file was given to the student by Dr. Schwesinger.
*  File Name: ast.ml *)
type data_type = Int_Type | Bool_Type

type expr =
  | ID of string
  | Int of int
  | Bool of bool
  | Add of expr * expr
  | Sub of expr * expr
  | Mult of expr * expr
  | Div of expr * expr
  | Pow of expr * expr
  | Greater of expr * expr
  | Less of expr * expr
  | GreaterEqual of expr * expr
  | LessEqual of expr * expr
  | Equal of expr * expr
  | NotEqual of expr * expr
  | Or of expr * expr
  | And of expr * expr
  | Not of expr

type stmt =
  | NoOp (* For parser termination *)
  | Seq of stmt * stmt (* True sequencing instead of lists *)
  | Declare of data_type * string
    (* Here the expr must be an id but students don't know polymorphic variants *)
  | Assign of string * expr (* Again, LHS must be an ID *)
  | If of
      expr * stmt * stmt (* If guard is an expr, body of each block is a stmt *)
  | For of string * expr * expr * stmt
    (* String is a variable, ints represent ranges of binding, body is a stmt *)
  | While of expr * stmt (* Guard is an expr, body is a stmt *)
  | Print of expr (* Print the result of an expression *)

let rec string_of_expr (e : expr) : string =
  let unparse_two (s : string) (e1 : expr) (e2 : expr) =
    s ^ "(" ^ string_of_expr e1 ^ ", " ^ string_of_expr e2 ^ ")"
  in

  match e with
  | ID s -> "ID \"" ^ s ^ "\""
  | Int n -> "Int " ^ string_of_int n
  | Bool b -> "Bool " ^ string_of_bool b
  | Add (e1, e2) -> unparse_two "Add" e1 e2
  | Sub (e1, e2) -> unparse_two "Sub" e1 e2
  | Mult (e1, e2) -> unparse_two "Mult" e1 e2
  | Div (e1, e2) -> unparse_two "Div" e1 e2
  | Pow (e1, e2) -> unparse_two "Pow" e1 e2
  | Equal (e1, e2) -> unparse_two "Equal" e1 e2
  | NotEqual (e1, e2) -> unparse_two "NotEqual" e1 e2
  | Greater (e1, e2) -> unparse_two "Greater" e1 e2
  | Less (e1, e2) -> unparse_two "Less" e1 e2
  | GreaterEqual (e1, e2) -> unparse_two "GreaterEqual" e1 e2
  | LessEqual (e1, e2) -> unparse_two "LessEqual" e1 e2
  | Or (e1, e2) -> unparse_two "Or" e1 e2
  | And (e1, e2) -> unparse_two "And" e1 e2
  | Not e -> "Not(" ^ string_of_expr e ^ ")"

let rec string_of_data_type (t : data_type) : string =
  match t with Int_Type -> "Int_Type" | Bool_Type -> "Bool_Type"

let rec string_of_stmt (s : stmt) : string =
  match s with
  | NoOp -> "NoOp"
  | Seq (s1, s2) -> "Seq(" ^ string_of_stmt s1 ^ ", " ^ string_of_stmt s2 ^ ")"
  | Declare (t, id) -> "Declare(" ^ string_of_data_type t ^ ", " ^ id ^ ")"
  | Assign (id, e) -> "Assign(" ^ id ^ ", " ^ string_of_expr e ^ ")"
  | If (guard, if_body, else_body) ->
      "If(" ^ string_of_expr guard ^ ", " ^ string_of_stmt if_body ^ ", "
      ^ string_of_stmt else_body ^ ")"
  | While (guard, body) ->
      "While(" ^ string_of_expr guard ^ ", " ^ string_of_stmt body ^ ")"
  | For (id, start, last, body) ->
      "For(" ^ id ^ "," ^ string_of_expr start ^ "," ^ string_of_expr last ^ ","
      ^ string_of_stmt body ^ ")"
  | Print e -> "Print(" ^ string_of_expr e ^ ")"
