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
