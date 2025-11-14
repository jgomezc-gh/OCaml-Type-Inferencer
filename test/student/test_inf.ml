open TestUtils.TestUtils_o
open P5.Ast_shared
open P5.Ast_o
open P5.Typeinference

let test_if_then_else_infer _ = 
  let ast = [
    "fun x -> if not true then not x else x"
  ] in
  let exp = [
    TArrow(TBool,TBool)
  ] in
  test_inf ast exp
