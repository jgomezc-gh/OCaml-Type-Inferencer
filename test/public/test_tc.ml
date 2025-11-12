open TestUtils.TestUtils_c
open P5.Ast_shared
open P5.Ast_c
open P5.Typecheck

module A = Alcotest
let ast = A.testable pp_stmt (=)

let test_typecheck_and _ = 
  (* int main(){
        x = true; 
        if(x){
          x = true && false;
        };
    } *)
  let ast = Seq(Assign("x",Bool_Type,Boolean(true)),
                If(VarID("x"),
                  Assign("x",Bool_Type,OpBin(And,Boolean(true),Boolean(false))),
                  NoOp)) in
  Alcotest.(check bool) "" true (typecheck ast)

let test_typecheck2 _ = 
  (* int main(){
        x = true; 
        x = 3;
    } *)
  let ast = Seq(Assign("x",Bool_Type,Boolean(true)),
                Assign("x",Bool_Type,Integer(3))) in
  type_error_handler (fun () -> ast |> typecheck |> ignore)

let test_typecheck_div _ = 
  (* int main(){
        x = 0; 
        y = 1 / x;
    } *)
  let ast = Seq (Assign ("x", Int_Type, Integer 0),
                Assign ("y", Int_Type, OpBin (Div, Integer 1, VarID "x"))) in
  Alcotest.(check bool) "" true (typecheck ast)


(* int main(){x = 1 + 2;} *)
let test_add = {typed=Assign("x",Int_Type,OpBin(Add,Integer(1),Integer(2)));
                       untyped=(Assign("x",Int_Type,OpBin(Add,Integer(1),Integer(2))));
                       should_typecheck=true;}

let test_typecheck_add  _ = 
  (*int main(){
      x = true;
      y = 1;
      y = (8 * x);
    } *)
  let ast =
    Seq (Assign ("x", Bool_Type, Boolean true),
    Seq (Assign ("y", Int_Type, Integer 1),
      Assign ("y", Int_Type, OpBin (Mult, Integer 8, VarID "x"))))
       in  type_error_handler (fun () -> ast |> typecheck |> ignore)
       
let test_typecheck_mult  _ = 
  (*int main(){
      x = true;
      y = 1;
      y = (8 * x);
    } *)
  let ast =
    Seq (Assign ("x", Bool_Type, Boolean true),
    Seq (Assign ("y", Int_Type, Integer 1),
      Assign ("y", Int_Type, OpBin (Mult, Integer 8, VarID "x"))))
       in  type_error_handler (fun () -> ast |> typecheck |> ignore)
   
let test_typecheck_sub  _ = 
  (* int main(){
      x = true;
      y = 1;
      y = (8 - x);
    } *)
  let ast =
    Seq (Assign ("x", Bool_Type, Boolean true),
    Seq (Assign ("y", Int_Type, Integer 1),
      Assign ("y", Int_Type, OpBin (Sub, Integer 8, VarID "x"))))
       in  type_error_handler (fun () -> ast |> typecheck |> ignore)

let test_typecheck_div2 _ =   
  (*int main(){
      x = true;
      y = 1;
      y = (8 / x);
    }*)
  let ast =
    Seq (Assign ("x", Bool_Type, Boolean true),
    Seq (Assign ("y", Int_Type, Integer 1),
      Assign ("y", Int_Type, OpBin (Div, Integer 8, VarID "x"))))
       in  type_error_handler (fun () -> ast |> typecheck |> ignore)

let test_typecheck_and2 _ = 
  (*int main(){
      x = 1;
      y = true && x;
    }  *)
  let ast =
    Seq (Assign ("x", Int_Type, Integer 1),
      Assign ("y", Bool_Type, OpBin (And, Boolean true, VarID "x")))
        in  type_error_handler (fun () -> ast |> typecheck |> ignore)

let test_typecheck_or _ = 
  (*int main(){
      x = 5;
      y = false || x;
    }  *)
  let ast =
    Seq (Assign ("x", Int_Type, Integer 5),
      Assign ("y", Bool_Type, OpBin (Or, Boolean false, VarID "x")))
        in  type_error_handler (fun () -> ast |> typecheck |> ignore)

  
let test_typecheck_not _ = 
  (*int main(){
      x = 5;
      y = !x;
    }  *)
  let ast =
    Seq (Assign ("x", Int_Type, Integer 5),
      Assign ("y", Bool_Type, OpNot (VarID "x")))
        in  type_error_handler (fun () -> ast |> typecheck |> ignore)
  

let test_typecheck_else _ =
  (* int main(){
      if (4 == 5){
       x = 2;
      } 
      else {
       y = 3;
      }
     } *)
  let ast = If (OpBin (Equal, Integer 4, Integer 5),
              Assign ("x", Unknown_Type 0, Integer 2),
              Assign ("y", Unknown_Type 1, Integer 3)) in
  Alcotest.(check bool) "" true (typecheck ast)


let test_typecheck_for _ = 
  (* int main() {
      x = true;
      for (a from 10 to x) {
        x = false;
      }
     }  *)
  let ast = Seq (Assign ("x", Bool_Type, Boolean true),
                For ("a", Integer 10, VarID "x", Assign ("x", Bool_Type, Boolean false))) in
  type_error_handler (fun () -> ast |> typecheck |> ignore)


let test_typecheck_if _ = 
  (* int main(){
      x = true;
      if (x == 1) {
          y = 1; 
      }
    } *)
  let ast = Seq (Assign ("x", Bool_Type, Boolean true),
              If (OpBin (Equal, VarID "x", Integer 1),
                Assign ("y", Unknown_Type 0, Integer 1), NoOp)) in
  type_error_handler (fun () -> ast |> typecheck |> ignore)


let test_typecheck_print _ = 
  (* int main() {
      x = true;
      y = 1;
      printf(x == y);
     } *)
  let ast = Seq (Assign ("x", Bool_Type, Boolean true),
              Seq (Assign ("y", Int_Type, Integer 1),
                Print (OpBin (Equal, VarID "x", VarID "y")))) in
  type_error_handler (fun () -> ast |> typecheck |> ignore)


let test_typecheck_while1 _ =   
  (* int main(){
        x = 1;
        while (x) {
          x = x + 1;
        } 
    } *)   
    let ast = 
      Seq (Assign ("x", Int_Type, Integer 1),
      While (VarID "x", 
        Assign ("x", Int_Type, OpBin (Add, VarID "x", Integer 1))))
    in type_error_handler (fun () -> ast |> typecheck |> ignore)
                       

let test_typecheck_while2 _ = 
    (* 
    int main(){
          x = true;
          y = read();
          while (x && y) {
            printf(y);
          }
    }  *)
  let ast = 
    Seq (Assign ("x", Bool_Type, Boolean true),
    Seq (Assign ("y", Unknown_Type 0, Value),
    While (OpBin (And, VarID "x", VarID "y"), Print (VarID "y"))))
  in   Alcotest.(check bool) "" true (typecheck ast)


 let test_typecheck_for67 _ = 
  (* int main() {
      y = 6;
      for (x from 6 to 7 ) {
          if (x == y) {
              printf(x );
            } else {
              printf(y + 1);
        }
      }
    } *)
  let ast =
    Seq (Assign ("y", Int_Type, Integer 6),
    For ("x", Integer 6, Integer 7,
      If (OpBin (Equal, VarID "x", VarID "y"), 
        Print (VarID "x"),
        Print (OpBin (Add, VarID "y", Integer 1)))))
  in  Alcotest.(check bool) "" true (typecheck ast)