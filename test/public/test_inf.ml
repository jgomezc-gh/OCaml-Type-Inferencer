open TestUtils.TestUtils_o
open P5.Ast_shared
open P5.Ast_o
open P5.Typeinference

let test_if_then_else_infer _ = 
  let ast = [
    "fun x -> if not true then not x else x"
    ;"fun x -> if not true then x else x"
    ;"fun x -> if not true then 4 else x"
    ;"fun x -> if not true then 4 else 5"
    ;"fun x -> if x then 4 else 5"
  ] in
  let exp = [
    TArrow(TBool,TBool)
    ;TArrow(TTick(0),TTick(0))
    ;TArrow(TInt,TInt)
    ;TArrow(TTick(0),TInt)
    ;TArrow(TBool,TInt)
  ] in
  test_inf ast exp

let test_math_infer _ =
  let ast = [
    "fun x -> 4 + x"
    ;"fun x -> x / x"
    ;"fun x -> x * 5"
    ;"fun x -> 6 - 5"
  ] in 
  let exp = [
    TArrow(TInt,TInt)
    ;TArrow(TInt,TInt)
    ;TArrow(TInt,TInt)
    ;TArrow(TTick(0),TInt)
  ] in 
  test_inf ast exp

let test_comparison_infer _ =
  let ast = [
    "fun x -> 6 < 5"   
    ;"fun x -> true < false"
    ;"fun x -> 6 < x"
    ;"fun x -> x < 5"
    ;"fun x -> true < x"
    ;"fun x -> x < true" 
    ;"fun x -> x < x"
    ;"fun x -> x"
  ] in 
  let exp = [
    TArrow(TTick(0),TBool)
    ;TArrow(TTick(0),TBool)
    ;TArrow(TInt,TBool)
    ;TArrow(TInt,TBool)
    ;TArrow(TBool,TBool)
    ;TArrow(TBool,TBool)
    ;TArrow(TTick(0),TBool)
    ;TArrow(TTick(0),TTick(0))
  ] in 
  test_inf ast exp

let test_application_infer _ =
  let ast = [
    "(fun x -> x) 3"
    ;"(fun x -> not x) true"
    ;"(fun x -> 4 + x) 4"
    ;"(fun x -> 4 < x) 4"
  ] in let exp = [
    TInt
    ;TBool
    ;TInt
    ;TBool
  ] in
  test_inf ast exp

let test_records_infer _ =
  let ast = [
    "{x=4;y=true}"
    ;"fun x -> {x=4;y=true}" 
  ] in let exp = [
    TRec([(Lab("x"),TInt);(Lab("y"),TBool)])
    ;TArrow(TTick(0),TRec([(Lab("x"),TInt);(Lab("y"),TBool)]))
  ] in 
  test_inf ast exp

let test_currying_infer _ =
  let ast = [
    "fun x -> fun y -> x + y"
    ;"fun x -> fun y -> if x then y else 6"
    ;"fun x -> fun y -> if true then y else 6"
    ;"fun x -> fun x -> if true then x else 6"
    ;"fun x -> fun y -> if y then true else false"
    ;"fun x -> fun x -> if x then 5 else 6"
  ] in let exp = [
    TArrow(TInt,TArrow(TInt,TInt))
    ;TArrow(TBool,TArrow(TInt,TInt))
    ;TArrow(TTick(0),TArrow(TInt,TInt))
    ;TArrow(TTick(0),TArrow(TInt,TInt))
    ;TArrow(TTick(0),TArrow(TBool,TBool))
    ;TArrow(TTick(0),TArrow(TBool,TInt))
  ] in 
  test_inf ast exp

let test_nested_let_infer _ =
  let ast = [
    "fun x -> let x = 6 in x"
  ] in let exp = [
    TArrow(TTick(0),TInt)
  ] in
  test_inf ast exp

let test_anonymous_function_infer _ =
  let ast = [
    "fun x -> if true then let y = x + 3 in true else false"
    ;"fun x -> fun y -> if true then x else y"
  ] in let exp = [
    TArrow(TInt,TBool)
    ;TArrow(TTick(0),TArrow(TTick(0),TTick(0)))
  ] in
  test_inf ast exp

let test_record_infer _ =
  let ast = [
    "{x=6}.x"
    ;"{x=fun x -> x}.x"
    ;"fun x -> {x=4;y=x}"
  ] in let exp = [
    TInt
    ;TArrow(TTick(0),TTick(0))
    ;TArrow(TTick(0),TRec([(Lab("x"),TInt);(Lab("y"),TTick(0))]))
  ] in test_inf ast exp

let test_infer_bad _ = 
  let ast = [
  "if 2 then 5 else 1"
  ;"3 && false"
  ;"3 < false"
  ;"(fun x -> x + 4) true"
  ;"fun x -> if x then x else 1"
  (*
  (If(Int(2),Int(5),Int(1)))
  ;(Binop(And,Int(3),Bool(false)))
  ;(Binop(Less,Int(3),Bool(false)))
  ;(App(Fun("x",Binop(Add,ID("x"),Int(4))),Bool(true)))
  ;(Fun("x",If(ID("x"),ID("x"),Int(1))))
  *)
  ] in
  tie ast;;
