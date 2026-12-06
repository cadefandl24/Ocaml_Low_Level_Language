(* Name: Cade Fandl
*  Major: Computer Science
*  Due Date: April 27, 2026
*  Course: CPSC-310
*  Proffesor: Schwesinger
*  Project:  #5
*  Description: This file holds test cases for project 5.
*  The test cases would focus on the eval_expr and eval_stmt.
*  File Name: student.ml *)

open Project5
open OUnit2
open Token
open Ast
open Eval


(* Function name: test_eval_expr
*  Description: This function will test my implementation of eval_expr.
*  Parameters: N/A
*  Return value: N/A *)
let test_eval_expr _ = 
   assert_equal (Int_Val 32)
    (eval_expr [] (Add(Int 16, Int 16))) ~msg: "eval_expr (1)";
  assert_equal (Int_Val (-15))
    (eval_expr [] (Sub(Int 15, Int 30))) ~msg: "eval_expr (2)";
  assert_equal (Int_Val 20)
    (eval_expr [] (Mult(Int 4, Int 5))) ~msg: "eval_expr (3)";
  assert_equal (Int_Val 32)
    (eval_expr [] (Div(Int 64, Int 2))) ~msg: "eval_expr (4)";
  assert_equal (Int_Val 25)
    (eval_expr [] (Pow(Int 5, Int 2))) ~msg: "eval_expr (5)";
  assert_equal (Bool_Val false)
    (eval_expr [] (And(Bool true, Bool false))) ~msg: "eval_expr (6)";
  assert_equal (Bool_Val true)
    (eval_expr [] (Or(Bool true, Bool false))) ~msg: "eval_expr (7)";
  assert_equal (Bool_Val false)
    (eval_expr [] (Not(Bool true))) ~msg: "eval_expr (8)";
  assert_equal (Bool_Val false)
    (eval_expr [] (Greater(Int 44, Int 44))) ~msg: "eval_expr (9)";
  assert_equal (Bool_Val true)
    (eval_expr [] (GreaterEqual(Int 44, Int 44))) ~msg: "eval_expr (10)";
  assert_equal (Bool_Val true)
    (eval_expr [] (Less(Int 1, Int 33))) ~msg: "eval_expr (11)";
  assert_equal (Bool_Val false)
    (eval_expr [] (LessEqual(Int 122, Int 22))) ~msg: "eval_expr (12)";
  assert_equal (Bool_Val true)
    (eval_expr [] (Equal(Int 22, Int 22))) ~msg: "eval_expr (13)";
  assert_equal (Bool_Val false)
    (eval_expr [] (NotEqual(Int 22, Int 22))) ~msg: "eval_expr (14)"

  


(* Function name: test_eval_stmt
*  Description: This function will test my implementation of eval_stmt.
*  Parameters: N/A
*  Return value: N/A *)
let test_eval_stmt _ = 
  assert_equal [("Solaire", Int_Val 99)]
    (eval_stmt [("Solaire", Int_Val 99)] NoOp)  ~msg: "eval_stmt (1)";
  assert_equal [("y", Int_Val 5); ("x", Int_Val 9); ("x", Int_Val 0); ("y", Int_Val 0)]
    (eval_stmt [("x", Int_Val 0); ("y", Int_Val 0)] 
      (Seq (Assign ("x", Int 9), Assign("y", Int 5))))  ~msg: "eval_stmt (2)";
  assert_equal [("x", Int_Val 0)]
    (eval_stmt [] (Declare(Int_Type, "x"))) ~msg: "eval_stmt (3)";
  assert_equal [("x", Int_Val 22);("x", Int_Val 0)]
    (eval_stmt [("x", Int_Val 0)] (Assign("x", Int 22))) ~msg: "eval_stmt (4)";
  assert_equal [("x", Int_Val 22);("x", Int_Val 0)]
    (eval_stmt [("x", Int_Val 0)] (Assign("x", Int 22))) ~msg: "eval_stmt (5)";
  assert_equal [("x", Int_Val 44); ("x", Int_Val 0)]
    (eval_stmt [("x", Int_Val 0)] (If(Bool false, Assign("x", Int 22), Assign("x", Int 44)))) 
      ~msg: "eval_stmt (6)";
  assert_equal [("x", Int_Val 3); ("x", Int_Val 2); ("x", Int_Val 1); ("x", Int_Val 0)]
    (eval_stmt [("x", Int_Val 0)] (While(Less(ID "x", Int 3), 
      Assign("x", Add(ID "x", Int 1))))) ~msg: "eval_stmt (7)";
  assert_equal [("x", Int_Val 5); ("x", Int_Val 5); ("x", Int_Val 4); ("x", Int_Val 4); ("x", Int_Val 3); 
                ("x", Int_Val 3); ("x", Int_Val 2); ("x", Int_Val 2); ("x", Int_Val 1); ("x", Int_Val 0)]
    (eval_stmt [("x", Int_Val 0)] (For("x", Int 1, Int 4, NoOp))) ~msg: "eval_stmt (8)"

  (* This test cases messes with output of the unit tests. Uncomment to run if needed. 
    Make sure to add the semi colon after (8) if so. *)
  (*assert_equal [("x", Int_Val 12);("x", Int_Val 0)]
    (eval_stmt [("x", Int_Val 12);("x", Int_Val 0)] (Print(ID("x")))) ~msg: "eval_stmt (9)"*)
  
let suite = "student" >::: [ 
  (*"sanity" >:: test_sanity *) 
  "eval_expr" >:: test_eval_expr;
  "eval_stmt" >:: test_eval_stmt
  ]
let _ = run_test_tt_main suite