
let () =
  Alcotest.run "Rizzo Location Tests" [
    "location tracking", Test_rizzo.location_tests;
    "BUILTIN TESTS", Test_builtins.builtin_tests;
    "PARSER/LEXER TESTS", Test_parser.parser_tests;
    "INT OPERATOR TESTS", Test_int_ops.int_operator_tests;
    "BOOL OPERATOR TESTS", Test_bool_ops.bool_operator_tests;
    "STRING TESTS", Test_strings.string_tests;
    "MAP2 TESTS", Test_map2.map2_tests;
    "LANGUAGE SERVICE TESTS", Test_language_service.tests;
    "SOURCE UNIT TESTS", Test_source_units.tests;
    "RUNTIME LOOKUP TESTS", Test_runtime_lookup.tests;
    "ANF TESTS", Test_anf.anf_tests;
    "LIFT TESTS", Test_lift.lift_tests;
    "LAMBDA TESTS", Test_lambda.lambda_tests;
    "COPY PROP TESTS", Test_copr.tests_copy_propagation;
    "DEAD LET TESTS", Test_dead_let.tests_dead_let;
    "SIMPLE PATTERN TESTS", Test_patterns.pattern_matching_tests;
    "RESET REUSE TESTS", Test_reset_reuse.reset_reuse_tests;
    "DESTINATION BACKEND TESTS", Test_destination_backend.tests;
    "SCALAR CONTINUATIONS TESTS", Test_scalar_continuations.tests;
    "WINDOWS RUNTIME TESTS", Test_runtime_windows.windows_runtime_tests;
    "END TO END TESTS", Test_end_to_end.end_to_end_tests;
    "CALLABLE REGRESSION TESTS", Test_callable_regressions.tests;
    "OWNERSHIP REGRESSION TESTS", Test_ownership_regressions.tests;
  ]
