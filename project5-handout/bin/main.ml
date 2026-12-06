open Project5
open Eval

type run_context = {
  filename : string option;
  print_report : bool;
  unparse : bool;
}

let print_usage () =
  print_string
    "\nThis file functions as a driver for interfacing with the language\n\n";
  print_string "Usage:\n";
  print_string
    "\tinterface <filename> : Simply run the program in file <filename> and exit\n";
  print_string "Flags:\n";
  print_string
    "\t--unparse / -U : Add one of these flags to print the stmt datatype \
     representing the program in <filename> instead of evaluating it\n";
  print_string
    "\t--report / -R : Add one of these flags to add a listing of variable \
     bindings created by your program. Great for debugging!\n\n";
  exit 1

(* Make sure there are args given *)
let args = match Array.to_list Sys.argv with _ :: t -> t | _ -> []

(* Process command line arguments to set up run context *)
let ctxt =
  List.fold_left
    (fun { filename = f; print_report = r; unparse = u } -> function
      | "--unparse" | "-U" -> { filename = f; print_report = r; unparse = true }
      | "--report" | "-R" -> { filename = f; print_report = true; unparse = u }
      | x -> { filename = Some x; print_report = r; unparse = u })
    { filename = None; print_report = false; unparse = false }
    args

(* Eval report print function *)
let print_eval_env_report (env : environment) : unit =
  print_string "--- BEGIN POST-EXECUTION ENVIRONMENT REPORT ---\n";

  List.iter
    (fun (var, value) ->
      let vs =
        match value with
        | Int_Val i -> string_of_int i
        | Bool_Val b -> string_of_bool b
      in

      Printf.printf "- %s => %s\n" var vs)
    env;

  print_string "---  END POST-EXECUTION ENVIRONMENT REPORT  ---\n"

let () =
  match ctxt.filename with
  | None -> print_usage ()
  | Some filename ->
      let ic = open_in filename in
      let all = In_channel.input_all ic in
      let toks = Lexer.tokenize all in
      let ast = Parser.parse_prog toks in
      if ctxt.unparse then (
        print_string @@ Ast.string_of_stmt ast;
        print_newline ())
      else
        let final_env = eval_stmt [] ast in
        if ctxt.print_report then (
          print_eval_env_report final_env;
          print_newline ())
