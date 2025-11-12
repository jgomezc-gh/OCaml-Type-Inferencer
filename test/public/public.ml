open Test_tc
open Test_inf
open TestUtils.TestUtils_c

let () = 
  let open Alcotest in
  run
  "public"
  [
    "typecheck", [
      test_case "tc_bool"         `Quick test_typecheck_and;
      test_case "tc_err"          `Quick test_typecheck2;
      test_case "tc_div"          `Quick test_typecheck_div;
      test_case "tc_and"          `Quick test_typecheck_and;
      test_case "tc_add"          `Quick (run_test ~mode:Typecheck test_add);
      test_case "tc_add2"         `Quick test_typecheck_add;
      test_case "tc_mult"         `Quick test_typecheck_mult;
      test_case "tc_sub"          `Quick test_typecheck_sub;  
      test_case "tc_div2"         `Quick test_typecheck_div2;
      test_case "tc_and2"         `Quick test_typecheck_and2;
      test_case "tc_or"           `Quick test_typecheck_or;
      test_case "tc_not"          `Quick test_typecheck_not;     
      test_case "tc_if_else"      `Quick test_typecheck_else;
      test_case "tc_for"          `Quick test_typecheck_for;
      test_case "tc_if_guard"     `Quick test_typecheck_if;
      test_case "tc_print"        `Quick test_typecheck_print;
      test_case "tc_while1"       `Quick test_typecheck_while1;
      test_case "tc_while2"       `Quick test_typecheck_while2;
      test_case "tc_for2"         `Quick test_typecheck_for67;
    ];
    "inference", [
      test_case "test_if_then_else_infer"       `Quick test_if_then_else_infer;
      test_case "test_math_infer"               `Quick test_math_infer;
      test_case "test_comparison_infer"         `Quick test_comparison_infer;
      test_case "test_application_infer"        `Quick test_application_infer;
      test_case "test_records_infer"            `Quick test_records_infer;
      test_case "test_currying_infer"           `Quick test_currying_infer;
      test_case "test_nested_let_infer"         `Quick test_nested_let_infer;
      test_case "test_anonymous_function_infer" `Quick test_anonymous_function_infer;
      test_case "test_record_infer"             `Quick test_record_infer;
      test_case "test_infer_bad"                `Quick test_infer_bad;
    ]
  ]