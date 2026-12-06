(* Name: Cade Fandl
*  Major: Computer Science
*  Due Date: April 27, 2026
*  Course: CPSC-310
*  Professor: Schwesinger
*  Project:  #5
*  Description: This file is an implementation of an interpreter low-level C language.
*  It will evaluate the AST created by the parser. It will handle both 
*  expressions and statements while checking for various errors such as 
*  division by 0, Type errors, and Declare errors.
*  File Name: eval.ml *)

open Ast
open Token

exception TypeError of string
exception DeclareError of string
exception DivByZeroError

type value = Int_Val of int | Bool_Val of bool
type environment = (string * value) list

(* FROM CLASS*)
(* Function name: extend 
*  Description: This function takes in an enviroment,
*  key and value. Then preappends that key and value to the 
*  front of the enviroment and returns it. This can be used to 
*  update a variable in the implementation of the evaluations.
*  Due to the left to right lookup function. So the new value
*  would be found first.
*  Parameters: env - the enviroment to preappend to
*              k - the key for the association list
*              v - the value associated with the key
*  Return value: env - the enviroment after the preappended key & value *)
let extend env k v = (k,v)::env 

(* Function name: lookup 
*  Description: This function takes in an enviroment and key
*  Then searches the enviroment recursively for the value.
*  This function will finally return a ast holding the expression
*  If the key is found then return the value associated with it, 
*  if not raise a DeclareError exception.
*  Parameters: env - the enviroment to search 
*              k - the key for the association list
*              v - the value associated with the key
*  Return value: v - the value associated with the key searched for
*                exception - a DeclareError if the key is not found  *)
let rec lookup env k = 
  match env with 
  | [] -> raise (DeclareError "undefined variable")
  | (k', v):: env' -> if k' = k then v 
                      else lookup env' k 

(* END OF FROM CLASS*)

(* Buffers for testing prints *)
let (print_buffer : Buffer.t) = Buffer.create 100

(* These are the prints you must use for the project *)
let print_output_string (s : string) : unit =
  Buffer.add_string print_buffer s;
  Stdlib.print_string s

let print_output_int (i : int) : unit = print_output_string (string_of_int i)
let print_output_bool (b : bool) : unit = print_output_string (string_of_bool b)
let print_output_newline () : unit = print_output_string "\n"

(* Function name: eval_expr 
*  Description: This function takes in an enviroment and expresion
*  and will recursively evaluate that expression and return either an value, 
*  such as Int_Val or Bool_Val. It will do so using pattern matching, 
*  while detecting various errors and raising an exception if one is found.
*  The expression rules were used to implement this function.
*  Parameters: env : enviroment - the enviroment used to evaluate
*              exp : expr - the expression to evaluate
*  Return value: value - Either an Int_Val or Bool_Val dependent on the expression *)
let rec eval_expr (env : environment) (exp : expr) : value =
  match exp with
  | ID(id) -> lookup env id 
  | Int(i) -> Int_Val i 
  | Bool(b) -> Bool_Val b 
  | Add(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with 
                   | Int_Val v1, Int_Val v2 -> Int_Val (v1 + v2)
                   | _ -> raise (TypeError "Add"))
  | Mult(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                    | Int_Val v1, Int_Val v2 -> Int_Val (v1 * v2)
                    | _ -> raise (TypeError "Mult"))
  | Sub(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with 
                   | Int_Val v1, Int_Val v2 -> Int_Val (v1 - v2)
                   | _ -> raise (TypeError "Sub"))
  | Div(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with 
                   |  Int_Val _, Int_Val 0 -> raise DivByZeroError
                   |  Int_Val v1, Int_Val v2 -> Int_Val (v1 / v2)
                   | _ -> raise (TypeError "Div"))
  | Pow(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with 
                   | Int_Val v1, Int_Val v2 -> 
                       Int_Val (int_of_float ((float_of_int v1) ** (float_of_int v2)))
                   | _ -> raise (TypeError "Pow"))
  | And(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                   | Bool_Val v1, Bool_Val v2 -> Bool_Val (v1 && v2)
                   | _ -> raise (TypeError "And"))
  | Or(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                   | Bool_Val v1, Bool_Val v2 -> Bool_Val (v1 || v2)
                   | _ -> raise (TypeError "Or"))
  | Not(e1) -> (match eval_expr env e1 with
               | Bool_Val v1 -> Bool_Val (not v1)
               | _ -> raise (TypeError "Not"))
  | Greater(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                       | Int_Val v1, Int_Val v2 -> Bool_Val (v1 > v2)
                       | _ -> raise (TypeError "Greater"))
  | Less(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                       | Int_Val v1, Int_Val v2 -> Bool_Val (v1 < v2)
                       | _ -> raise (TypeError "Less"))
  | GreaterEqual(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                       | Int_Val v1, Int_Val v2 -> Bool_Val (v1 >= v2)
                       | _ -> raise (TypeError "GreaterEqual"))
  | LessEqual(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                       | Int_Val v1, Int_Val v2 -> Bool_Val (v1 <= v2)
                       | _ -> raise (TypeError "LessEqual"))
  | Equal(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                     | Int_Val v1, Int_Val v2 -> Bool_Val (v1 = v2)
                     | Bool_Val v3, Bool_Val v4 -> Bool_Val (v3 = v4)
                     | _ -> raise (TypeError "Equal"))
  | NotEqual(e1, e2) -> (match eval_expr env e1, eval_expr env e2 with
                        | Int_Val v1, Int_Val v2 -> Bool_Val (v1 <> v2)
                        | Bool_Val v3, Bool_Val v4 -> Bool_Val (v3 <> v4)
                        | _ -> raise (TypeError "NotEqual"))

(* Function name: eval_stmt
*  Description: This function takes in an enviroment and statement
*  and will recursively evaluate that statement and return an enviroment, 
*  It will do so using pattern matching, while calling the previously implemented
*  eval_expr function. The statement rules and operational semantics were used to 
*  implement this function.
*  Parameters: env - the enviroment used to evaluate
*              s :  - the statement to evaluate
*  Return value: env -  the updated or unchanged enviroment *)                        
let rec eval_stmt env s = 
  match s with
  | NoOp -> env
  | Seq(s1, s2) -> 
     let new_env = eval_stmt env s1 in
     eval_stmt new_env s2 
  | Declare(t, id) -> 
     if List.mem_assoc id env then raise (DeclareError "Declare")
     else (match t with 
          | Int_Type -> extend env id (Int_Val 0)
          | Bool_Type -> extend env id (Bool_Val false))
  | Assign(id, e) ->
     let new_val = eval_expr env e in
     let old_val = lookup env id in 
     (match new_val, old_val with
     | Int_Val _, Int_Val _ -> extend env id new_val
     | Bool_Val _, Bool_Val _ -> extend env id new_val
     | _ -> raise (TypeError "Assign"))
  | If(guard, if_body, else_body) ->
     (match eval_expr env guard with 
     | Bool_Val true -> eval_stmt env if_body
     | Bool_Val false -> eval_stmt env else_body
     | _ -> raise (TypeError "If"))
  | While(guard, body) ->
    (match eval_expr env guard with 
    | Bool_Val true -> let new_env = eval_stmt env body in
                       eval_stmt new_env s 
    | Bool_Val false -> env 
    | _ -> raise (TypeError "While"))
  | For(id, start, last, body) ->
      (match eval_expr env start, eval_expr env last with
      | Int_Val v1, Int_Val v2 -> 
        if v1 > v2 then extend env id (Int_Val v1)
        else 
          let env1 = extend env id (Int_Val v1) in 
          let env2 = eval_stmt env1 body in
          let env3 = extend env2 id (Int_Val (v1 + 1)) in
          eval_stmt env3 (For (id, ID(id), last, body))
      | _ -> raise (TypeError "For"))
  | Print e -> (match eval_expr env e with 
               | Int_Val v1 -> print_output_int(v1);
                 print_output_newline();
                 env
               | Bool_Val v1 -> print_output_bool(v1);
                 print_output_newline();
                 env)
  

        


