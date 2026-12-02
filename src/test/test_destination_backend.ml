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

let tests = [
  Alcotest.test_case "immediate direct call cycles" `Quick test_direct_cycles;
  Alcotest.test_case "exact higher order adapters" `Quick test_higher_order_adapters;
]
