open P5
open Ast_shared
open Ast_c
open Typecheck

module A = Alcotest

type run_test_mode = Typecheck

(* toplevel expressions are statements *)
(* we can use normal structural equality for 
   this and ppx_deriving gives us a pretty printer! *)
let ast = A.testable pp_stmt (=)

let parse_c_expr s =
  let lexbuf = Lexing.from_string s in
  let ast = Parser_c.prog Lexer_c.token lexbuf in
  ast

let type_error_handler erroneous =
  (* checks that result of thunk passed in (erroneous) produces any typeError *)
  A.match_raises
    ""
    (fun e -> match e with TypeError(_) -> true | _ -> false)
    erroneous

let declare_error_handler erroneous =
  (* checks that result of thunk passed in (erroneous) produces any declareError *)
  A.match_raises
    ""
    (fun e -> match e with DeclareError(_) -> true | _ -> false)
    erroneous

type test_input = {untyped:stmt;typed:stmt;should_typecheck:bool}

let run_test ~mode {typed=typed; should_typecheck=our_type; untyped=untyped} _ =
  match mode with
  | Typecheck ->
      if our_type then
      let student = typed |> typecheck in
      A.(check bool)
        ("Type error:\nexpected: " 
          ^ if our_type then "true got error" else "error got true")
        our_type
        student
      else
        type_error_handler (fun () -> typed |> typecheck |> ignore)