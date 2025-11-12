open P5
open Ast_shared
open Ast_o
open Typeinference

module A = Alcotest

let parse_o_expr s =
  let lexbuf = Lexing.from_string s in
  let ast = Parser_o.prog Lexer_o.token lexbuf in
  ast

(* polymorphic types are alpha equivalent *)
let eq t1 t2 = 
  let rec alpha_convert tree c = 
    match tree with 
     TInt -> TInt,c
    |TBool -> TBool,c
    |TTick(x) -> TTick(c),c+1
    |TArrow(x,y) -> let (x',c') = alpha_convert x c in 
                    let (y',c'') = alpha_convert y c' in
                    TArrow(x',y'),c''
    |TRec(kvs) -> let sorted = (List.sort (fun (k1,v1) (k2,v2) -> if k1 > k2 then 1 else -1) kvs) in
                  let t,c''' = List.fold_left 
                    (fun (a,c') (k,v) -> let (t',c'') = alpha_convert v c' in 
                                         ((k,t')::a,c''))
                    ([],c)
                    sorted in 
                  TRec(t),c'''
    |_ -> tree,c in
  let (t1,_)= alpha_convert t1 0 in
  let (t2,_)= alpha_convert t2 0 in
  t1 = t2

(* alcotest comparator for exptypes *)
let exptyp = A.testable pp_o_exptype eq

(* test inferring parsed expressions is alpha eq to results *)
let test_inf exprs expects =
  try 
    List.iter2 
    (fun prog result -> 
      prog 
      |> parse_o_expr 
      |> infer 
      |> A.check exptyp "Inference did not result in correct type." result)
    exprs
    expects
  with
  | Invalid_argument _ -> failwith "malformed tests, input/result lists are diff length"


(* test inferencing failures (tie -> type inference error) *)
let tie =
  List.iter 
  (fun prog -> 
    A.match_raises 
    "Fails to raise an error when inference fails." 
    (function | TypeError _ | Failure _ -> true | _ -> false) 
    (fun () -> prog |> parse_o_expr |> infer |> ignore))
