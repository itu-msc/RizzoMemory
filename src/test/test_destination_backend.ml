open Rizzoc.RefCount
open Rizzoc.Ast

let test_direct_cycles () =
  let signal =
    FnLet ("sig", RCtor (Signal { head = Const (CInt 42); tail = Const CNever }),
           FnRet (Var "sig"))
  in
  let forward f = FnLet ("result", RCall (f, [Var "n"]), FnRet (Var "result")) in
  let nonterminal f = FnLet ("ignored", RCall (f, [Var "n"]), FnDec ("ignored", signal)) in
  let branch body = FnCase ("n", [
    { tag = Some 0; num_fields = Some 0; body = signal };
    { tag = None; num_fields = None; body };
  ]) in
  let fn name body = name, Fun (["n"], body) in
  (* Synthetic final RC IR exercises mutual calls even though the source
     frontend does not support this mutual recursion fixture. *)
  let program = RefProg { globals = []; functions = [
    fn "first" (nonterminal "second");
    fn "second" (branch (forward "first"));
    fn "self" (nonterminal "self");
    fn "caller" (forward "second");
    fn "partial" (FnLet ("closure", RPartialApp ("partial", []), FnDec ("closure", signal)));
    fn "acyclic" signal;
    fn "acyclic_caller" (forward "acyclic");
    fn "entry" (FnRet (Const (CInt 0)));
  ] } in
  let path = Filename.temp_file "destination-cycles" ".c" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
    Rizzoc.emit program path;
    let source = In_channel.with_open_bin path In_channel.input_all in
    let contains substring = Test_end_to_end.contains_substring ~text:source ~substring in
    let check_claim name expected =
      Alcotest.(check bool) ("destination claim in " ^ name) expected
        (contains ("rz_destination_claim(rizz_" ^ name ^ ")"))
    in
    List.iter (fun name -> check_claim name false) ["first"; "second"; "self"; "caller"];
    List.iter (fun name -> check_claim name true) ["partial"; "acyclic"; "acyclic_caller"];
    Alcotest.(check bool) "acyclic call forwards" true (contains "rz_call_destination(rizz_acyclic,");
    Alcotest.(check bool) "cycle call does not forward" false (contains "rz_call_destination(rizz_second,");
    Alcotest.(check bool) "no adapter marker" false (contains "RZ_DESTINATION_HO_ADAPTERS");
    Alcotest.(check bool) "no adapter predicate" false (contains "rz_destination_is_adapter")
  )

let test_higher_order_adapters () =
  let ret = FnRet (Var "result") in
  let app = RVarApp ("f", Var "x") in
  let body rhs = FnLet ("result", rhs, ret) in
  let forward callee = body (RCall (callee, [Var "f"; Var "x"])) in
  let fn name body = name, Fun (["f"; "x"], body) in
  let program = RefProg { globals = []; functions = [
    fn "wrapper2" (forward "wrapper1");
    fn "wrapper1" (forward "apply'");
    fn "apply'" (body app);
    fn "cleanup" (FnLet ("result", app, FnDec ("x", ret)));
    fn "increment" (FnInc ("f", body app));
    fn "extra" (FnLet ("tmp", RConst (CInt 0), body app));
    fn "rebound" (FnLet ("f", app, FnRet (Var "f")));
    fn "rebound_arg" (FnLet ("x", app, FnRet (Var "x")));
    fn "wrong_return" (FnLet ("result", app, FnRet (Var "x")));
    fn "reverse_apply" (body (RVarApp ("x", Var "f")));
    fn "constant_arg" (body (RVarApp ("f", Const (CInt 0))));
    fn "permuted" (body (RCall ("apply'", [Var "x"; Var "f"])));
    fn "repeated_arg" (body (RCall ("apply'", [Var "f"; Var "f"])));
    fn "cleanup_wrapper" (FnLet ("result", RCall ("apply'", [Var "f"; Var "x"]), FnDec ("x", ret)));
    fn "rebound_wrapper" (FnLet ("x", RCall ("apply'", [Var "f"; Var "x"]), FnRet (Var "x")));
    fn "cycle1" (forward "cycle2");
    fn "cycle2" (forward "cycle1");
    fn "self" (forward "self");
    fn "nonadapter_caller" (forward "cleanup");
    "duplicate_params", Fun (["f"; "f"], body (RVarApp ("f", Var "f")));
    "extra_param", Fun (["f"; "x"; "z"], body app);
    fn "entry" (FnRet (Const (CInt 0)));
  ] } in
  let path = Filename.temp_file "destination-adapters" ".c" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
    Rizzoc.emit program path;
    let source = In_channel.with_open_bin path In_channel.input_all in
    let contains substring = Test_end_to_end.contains_substring ~text:source ~substring in
    Alcotest.(check bool) "guarded marker before include" true
      (contains "#if defined(RZ_HEAP_DESTINATION) && defined(RZ_HEAP_DESTINATION_HO) && RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO\n#define RZ_DESTINATION_HO_ADAPTERS 1\n#endif\n#include \"rizzo.h\"");
    Alcotest.(check bool) "exact guarded adapter predicate" true
      (contains "#if RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO\nstatic bool rz_destination_is_adapter(rz_fun *fn) {\n    return fn == _rizz_apply_ || fn == rizz_wrapper1 || fn == rizz_wrapper2;\n}\n#endif\n");
    Alcotest.(check bool) "ordinary apply stays boxed" true
      (contains "rz_box_t rizz_result = rz_apply1(rz_unbox_ptr(rizz_f), rizz_x);");
    Alcotest.(check bool) "ordinary wrapper stays boxed" true
      (contains "rz_box_t rizz_result = rz_call(_rizz_apply_, 2, (rz_box_t[]){rizz_f, rizz_x});");
    Alcotest.(check bool) "no destination claim" false (contains "rz_destination_claim(");
    Alcotest.(check bool) "no direct destination call" false (contains "rz_call_destination(")
  )

let test_delay_fusion_metadata () =
  let ret = FnRet (Var "result") in
  let body rhs = FnLet ("result", rhs, ret) in
  let pap target = RPartialApp (target, [Var "capture"]) in
  let call target = RCall (target, [Var "capture"; Var "unit_arg"]) in
  let fn name body = name, Fun (["capture"; "unit_arg"], body) in
  let target name = name, Fun (["a"; "b"], FnDec ("b", FnRet (Var "a"))) in
  let entry = "entry", Fun (["unused"], FnRet (Const (CInt 0))) in
  let positives = [
    fn "wrapper2" (body (call "wrapper1"));
    fn "wrapper1" (FnLet ("result", call "leaf'", FnDec ("unit_arg", ret)));
    fn "leaf'" (body (pap "target'"));
    fn "unit_cleanup" (FnLet ("result", pap "target'", FnDec ("unit_arg", ret)));
  ] in
  let negatives = [
    fn "capture_inc" (FnInc ("capture", body (pap "target'")));
    fn "capture_dec" (FnLet ("result", pap "target'", FnDec ("capture", ret)));
    fn "result_dec" (FnLet ("result", pap "target'", FnDec ("result", ret)));
    fn "extra_cleanup" (FnLet ("result", pap "target'", FnDec ("unit_arg", FnDec ("unit_arg", ret))));
    fn "extra_effect" (FnLet ("tmp", RCall ("random_int", [Const (CInt 0)]), body (pap "target'")));
    fn "wrong_return" (FnLet ("result", pap "target'", FnRet (Var "capture")));
    fn "rebound" (FnLet ("capture", pap "target'", FnRet (Var "capture")));
    fn "rebound_unit" (FnLet ("unit_arg", pap "target'", FnRet (Var "unit_arg")));
    fn "global_result" (FnLet ("global", pap "target'", FnRet (Var "global")));
    fn "function_result" (FnLet ("target'", pap "target'", FnRet (Var "target'")));
    fn "wrong_capture" (body (RPartialApp ("target'", [Var "unit_arg"])));
    fn "constant_capture" (body (RPartialApp ("target'", [Const (CInt 0)])));
    fn "extra_capture" (body (RPartialApp ("target'", [Var "capture"; Var "unit_arg"])));
    fn "no_capture" (body (RPartialApp ("target'", [])));
    fn "builtin_target" (body (pap "add"));
    fn "arity_one" (body (pap "unary"));
    fn "arity_three" (body (pap "ternary"));
    fn "duplicate_target" (body (pap "duplicate"));
    fn "colliding_target" (body (pap "ta'rget_"));
    fn "permuted" (body (RCall ("leaf'", [Var "unit_arg"; Var "capture"])));
    fn "repeated_arg" (body (RCall ("leaf'", [Var "capture"; Var "capture"])));
    fn "extra_arg" (body (RCall ("leaf'", [Var "capture"; Var "unit_arg"; Var "capture"])));
    fn "missing_arg" (body (RCall ("leaf'", [Var "capture"])));
    fn "unknown_callee" (body (call "unknown"));
    fn "uncertified_callee" (body (call "capture_inc"));
    fn "wrapper_capture_dec" (FnLet ("result", call "leaf'", FnDec ("capture", ret)));
    fn "wrapper_wrong_return" (FnLet ("result", call "leaf'", FnRet (Var "unit_arg")));
    fn "cycle1" (body (call "cycle2"));
    fn "cycle2" (body (call "cycle1"));
    fn "self" (body (call "self"));
    "duplicate_params", Fun (["capture"; "capture"], body (pap "target'"));
    "extra_param", Fun (["capture"; "unit_arg"; "other"], body (pap "target'"));
    "colliding_params", Fun (["ca'pture_"; "ca_pture'"], body (RPartialApp ("target'", [Var "ca'pture_"])));
    "colliding_result", Fun (["ca'pture_"; "unit_arg"],
      FnLet ("ca_pture'", RPartialApp ("target'", [Var "ca'pture_"]), FnRet (Var "ca_pture'")));
    "global_param", Fun (["global"; "unit_arg"], body (RPartialApp ("target'", [Var "global"])));
    "function_param", Fun (["target'"; "unit_arg"], body (RPartialApp ("target'", [Var "target'"])));
    "colliding_global_param", Fun (["gl_obal'"; "unit_arg"], body (RPartialApp ("target'", [Var "gl_obal'"])));
    fn "dupli_leaf" (body (pap "target'"));
    fn "dupli_leaf" (body (pap "target'"));
    fn "coll'ide_" (body (pap "target'"));
    fn "coll_ide'" (body (pap "target'"));
  ] in
  let other_functions = [
    target "target'";
    target "duplicate";
    target "duplicate";
    target "ta'rget_";
    target "ta_rget'";
    "unary", Fun (["a"], FnRet (Var "a"));
    "ternary", Fun (["a"; "b"; "c"], FnDec ("b", FnDec ("c", FnRet (Var "a"))));
    entry;
  ] in
  let with_source functions check =
    let program = RefProg {
      functions;
      globals = ["global", FnRet (Const (CInt 0)); "gl'obal_", FnRet (Const (CInt 0))];
    } in
    let path = Filename.temp_file "delay-fusion-metadata" ".c" in
    Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
      Rizzoc.emit program path;
      let source = In_channel.with_open_bin path In_channel.input_all in
      let contains substring = Test_end_to_end.contains_substring ~text:source ~substring in
      check contains
    )
  in
  with_source (positives @ negatives @ other_functions) (fun contains ->
    Alcotest.(check bool) "guarded marker before include" true
      (contains "#if defined(RZ_HEAP_DELAY_FUSION) && RZ_HEAP_DELAY_FUSION\n#define RZ_DELAY_FUSION_METADATA 1\n#endif\n#include \"rizzo.h\"");
    Alcotest.(check bool) "exact guarded target lookup" true
      (contains ("#if defined(RZ_HEAP_DELAY_FUSION) && RZ_HEAP_DELAY_FUSION\n"
        ^ "static rz_fun *rz_delay_fusion_target(rz_fun *fn) {\n"
        ^ "    if (fn == _rizz_leaf_) return _rizz_target_;\n"
        ^ "    if (fn == rizz_unit_cleanup) return _rizz_target_;\n"
        ^ "    if (fn == rizz_wrapper1) return _rizz_target_;\n"
        ^ "    if (fn == rizz_wrapper2) return _rizz_target_;\n"
        ^ "    return NULL;\n}\n#endif\n"));
    Alcotest.(check bool) "ordinary leaf still constructs PAP" true
      (contains "rz_box_t rizz_result = rz_lift_c_fun(_rizz_target_, 2, (rz_box_t[]){rizz_capture}, 1);");
    Alcotest.(check bool) "ordinary wrapper preserves cleanup" true
      (contains ("rz_box_t rizz_result = rz_call(_rizz_leaf_, 2, (rz_box_t[]){rizz_capture, rizz_unit_arg});\n"
        ^ "    rz_refcount_dec_box(rizz_unit_arg);\n    return rizz_result;"))
  );
  with_source (negatives @ other_functions) (fun contains ->
    Alcotest.(check bool) "no marker without certified bodies" false (contains "RZ_DELAY_FUSION_METADATA");
    Alcotest.(check bool) "no target lookup without certified bodies" false (contains "rz_delay_fusion_target")
  )

let tests = [
  Alcotest.test_case "immediate direct call cycles" `Quick test_direct_cycles;
  Alcotest.test_case "exact higher order adapters" `Quick test_higher_order_adapters;
  Alcotest.test_case "exact Delay fusion metadata" `Quick test_delay_fusion_metadata;
]
