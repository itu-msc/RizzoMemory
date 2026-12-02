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
    Alcotest.(check bool) "cycle call does not forward" false (contains "rz_call_destination(rizz_second,")
  )

let tests = [Alcotest.test_case "immediate direct call cycles" `Quick test_direct_cycles]
