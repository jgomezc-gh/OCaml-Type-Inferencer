open Test_tc
open Test_inf
open TestUtils.TestUtils_c

let () = 
  let open Alcotest in
  run
  "student"
  [
    "typecheck", [
      test_case "tc_default"         `Quick test_typecheck_and;
    ];
    "inference", [
      test_case "test_default_infer"       `Quick test_if_then_else_infer;
    ]
  ]