open Rizzoc.RefCount

module S = Rizzoc.Collections.StringSet

(* Copy the standard library definition so the fixture needs no external files. *)
let generic_map = {|
fun map f s =
    match s with
    | x :: xs -> f x :: (map f |> xs)
|}

let formula_and_caller = {|
fun formula cap x : Int -> Int -> Int = cap + x
fun caller cap s = map (formula cap) s
|}

let keep_caller = {|
@effectful fun scalar_test_keep _ = 0
fun entry _ = scalar_test_keep caller
|}

let positive_source = generic_map ^ formula_and_caller ^ keep_caller

let regression_definitions = generic_map ^ formula_and_caller ^ {|
fun label cap x : String -> String -> String = cap + x
fun effect cap x : Int -> Int -> Int =
    let _ = move_cursor cap x in
    cap + x
fun ternary a b x : Int -> Int -> Int -> Int = a + b + x
@effectful fun scalar_test_keep _ = 0

fun generic f s = map f s
fun escaped cap s =
    let f = formula cap in
    (map f s, f)
fun shared cap s =
    let f = formula cap in
    (map f s, map f s)
fun observed cap s =
    let f = formula cap in
    let _ = scalar_test_keep f in
    map f s
fun managed cap s = map (label cap) s
fun effectful cap s = map (effect cap) s
fun multicapture a s = map (ternary a 1) s
fun partial a s = map (ternary a) s
fun nested cap s =
    if cap == 0 then map (formula cap) s else s
fun nonterminal cap s = (map (formula cap) s, 0)
|}

let regression_source = regression_definitions ^ {|
fun entry _ = scalar_test_keep
    (caller, (generic, (escaped, (shared, (observed, (managed, (effectful,
    (multicapture, (partial, (nested, nonterminal))))))))))
|}

let rejected_source = regression_definitions ^ {|
fun entry _ = scalar_test_keep
    (generic, (escaped, (shared, (observed, (managed, (effectful,
    (multicapture, (partial, (nested, nonterminal)))))))))
|}

(* The exact RC map without constructor reuse is selected for specialization. *)
let final_rc ?(reuse_mode = Disabled) source =
  let parsed = Rizzoc.Parser.parse_string source in
  let { typed_program = typed; type_errors; type_definitions } : Rizzoc.TypeCheck.typing_result =
    Rizzoc.TypeCheck.typecheck parsed
  in
  Alcotest.(check int) "fixture type errors" 0 (List.length type_errors);
  let lowered = Rizzoc.lower_typed_program typed in
  let transformed = Rizzoc.apply_transforms lowered in
  let _, program =
    Rizzoc.ref_count ~reuse_mode
      (Rizzoc.TypeCheck.type_definitions_to_ctor_mappings type_definitions) transformed
  in
  let eligible = Rizzoc__Typed_backend.select ~typed ~lowered ~transformed program in
  program, eligible

let functions (RefProg { functions; _ }) = functions

let function_named name program =
  match List.assoc_opt name (functions program) with
  | Some fn -> fn
  | None -> Alcotest.failf "missing function %s" name

let check_eq_program message expected actual =
  Alcotest.(check bool) message true (expected = actual)

let specialize = Rizzoc__Scalar_continuations.specialize
let specialize_with_metadata = Rizzoc__Scalar_continuations.specialize_with_metadata

let with_temp_c f =
  let path = Filename.temp_file "scalar-continuations" ".c" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
    f path;
    In_channel.with_open_bin path In_channel.input_all)

let compile_c ?scalar_continuations_mode source =
  Rizzoc.Utilities.new_name_reset ();
  with_temp_c (Rizzoc.compile_from_string ~reuse_mode:Disabled
    ~perceus_mode:Rizzoc.Off ~typed_backend_mode:Rizzoc.Typed_backend_off
    ~list_performance_mode:Rizzoc.List_performance_off
    ?scalar_continuations_mode source)

let mangle name =
  if String.contains name '\''
  then "_rizz_" ^ String.map (function '\'' -> '_' | c -> c) name
  else "rizz_" ^ name

let contains source substring = Test_end_to_end.contains_substring ~text:source ~substring

let check_contains message source substring =
  Alcotest.(check bool) message true (contains source substring)

let block source header =
  let rec take = function
    | [] -> Alcotest.failf "unterminated C definition: %s" header
    | "}" :: _ -> ["}"]
    | line :: rest -> line :: take rest
  in
  let rec find = function
    | [] -> Alcotest.failf "missing C definition: %s" header
    | line :: rest when line = header -> String.concat "\n" (line :: take rest)
    | _ :: rest -> find rest
  in
  find (String.split_on_char '\n' source)

let function_body source name =
  block source (Printf.sprintf "rz_box_t %s(size_t _, rz_box_t* args) {" (mangle name))

let delay_lookup source = block source "static rz_fun *rz_delay_fusion_target(rz_fun *fn) {"

let tail_guard =
  "#if defined(RZ_HEAP_DESTINATION) && RZ_HEAP_DESTINATION && defined(RZ_HEAP_TAIL_REPLACEMENT) && RZ_HEAP_TAIL_REPLACEMENT\n"

let check_tail_metadata source targets =
  match targets with
  | [] ->
      Alcotest.(check bool) "no tail replacement marker" false (contains source "RZ_TAIL_REPLACEMENT_METADATA");
      Alcotest.(check bool) "no tail replacement lookup" false (contains source "rz_tail_replacement_formula")
  | _ ->
      check_contains "tail replacement marker requires both flags before header" source
        (tail_guard ^ "#define RZ_TAIL_REPLACEMENT_METADATA 1\n#endif\n#include \"rizzo.h\"\n");
      let rows = List.map (fun (thunk, formula) ->
        Printf.sprintf "    if (fn == %s) return %s;\n" (mangle thunk) (mangle formula)) targets in
      check_contains "exact tail replacement lookup requires both flags" source
        (tail_guard ^ "static rz_fun *rz_tail_replacement_formula(rz_fun *fn) {\n"
         ^ String.concat "" rows ^ "    return NULL;\n}\n#endif\n")

let check_targets message expected actual =
  Alcotest.(check (list (pair string string))) message (List.sort compare expected) (List.sort compare actual)

let check_metadata source thunk target =
  let line = Printf.sprintf "if (fn == %s) return %s;" (mangle thunk) (mangle target) in
  Alcotest.(check bool) ("Delay fusion target for " ^ thunk) true
    (contains (delay_lookup source) line)

let test_specialization () =
  let before, eligible = final_rc regression_source in
  let check_eligible name expected =
    Alcotest.(check bool) ("formula eligibility: " ^ name) expected (S.mem name eligible)
  in
  check_eligible "formula" true;
  check_eligible "ternary" true;
  check_eligible "label" false;
  check_eligible "effect" false;

  (* Check that the positive fixture reaches the pass in its intended form. *)
  (match function_named "caller" before with
   | Fun ([cap; source],
       FnLet (pap, RPartialApp (wrapper, [Var captured]),
         FnLet (result, RCall ("map", [Var callback; Var signal]), FnRet (Var returned))))
       when cap = captured && source = signal && pap = callback && result = returned ->
         (match function_named wrapper before with
          | Fun ([cap; head], FnLet (result, RCall ("formula", [Var a; Var b]),
              FnDec (drop_head, FnDec (drop_cap, FnRet (Var returned)))))
              when a = cap && b = head && drop_head = head && drop_cap = cap
                   && result = returned -> ()
          | _ -> Alcotest.fail "fixture does not transfer an all-owned formula wrapper")
   | _ -> Alcotest.fail "fixture does not transfer a fresh callback to map");

  let after, targets = specialize_with_metadata ~eligible before in
  check_eq_program "legacy specialization returns the same program" after (specialize ~eligible before);
  let originals = functions before in
  let clones = List.filter (fun (name, _) -> not (List.mem_assoc name originals)) (functions after) in
  List.iter (fun (name, fn) ->
    if name <> "caller" then
      Alcotest.(check bool) (name ^ " is unchanged") true (fn = function_named name after)
  ) originals;
  Alcotest.(check int) "only a map and a thunk are cloned" 2 (List.length clones);

  let clone_name =
    match function_named "caller" after with
    | Fun ([capture; source], FnLet (result, RCall (clone, [Var cap; Var signal]), FnRet (Var ret)))
      when capture = cap && source = signal && result = ret && List.mem_assoc clone clones -> clone
    | _ -> Alcotest.fail "caller must transfer the capture directly to its cloned map"
  in
  let original_fallback =
    match function_named "map" before with
    | Fun (_, FnCase (_, [_; fallback])) -> fallback
    | _ -> Alcotest.fail "fixture does not contain the generic map case"
  in
  let thunk_name =
    match function_named clone_name after with
    | Fun ([capture; s], FnCase (scrutinee, [
        { tag = Some 0; num_fields = Some 5;
          body =
            FnLet (head, RProj (0, projected),
              FnInc (owned_head,
                FnLet (tail, RCtor (Ctor { tag = 2; fields = [Var tail_source] }),
                  FnLet (value, RCall ("formula", [Var cap; Var x]),
                    FnDec (drop_head,
                      FnLet (pap, RPartialApp (thunk, [Var carried]),
                        FnLet (delay, RCtor (Ctor { tag = 0; fields = [Var delayed] }),
                          FnLet (app, RCtor (Ctor { tag = 6; fields = [Var fn; Var input] }),
                            FnLet (signal, RCtor (Signal { head = Var output; tail = Var next }),
                              FnRet (Var returned)))))))))) };
        fallback]))
      when scrutinee = s && projected = s && owned_head = head && tail_source = s
        && cap = capture && x = head && drop_head = head && carried = capture
        && delayed = pap && fn = delay && input = tail && output = value
        && next = app && returned = signal ->
          Alcotest.(check bool) "fallback and its ownership order are unchanged" true
            (original_fallback = fallback);
          thunk
    | _ -> Alcotest.fail "cloned map must call the formula and retain the immediate capture"
  in
  Alcotest.(check bool) "cloned thunk is newly declared" true
    (List.mem_assoc thunk_name clones && thunk_name <> clone_name);
  (match function_named thunk_name after with
   | Fun ([capture; unit_arg],
       FnLet (pap, RPartialApp (target, [Var cap]), FnDec (dropped, FnRet (Var returned))))
     when target = clone_name && cap = capture && dropped = unit_arg && returned = pap -> ()
   | _ -> Alcotest.fail "cloned Delay thunk must return an all-owned PAP of the cloned map");

  check_targets "only the exact cloned thunk maps to the borrowed formula" [thunk_name, "formula"] targets;

  let plain_source = with_temp_c (Rizzoc.emit after) in
  let source = with_temp_c (Rizzoc__Backend_c.emit_c_code ~tail_replacement_targets:targets after) in
  check_tail_metadata plain_source [];
  check_tail_metadata source targets;
  check_metadata source thunk_name clone_name;
  Alcotest.(check string) "tail replacement does not change Delay fusion lookup"
    (delay_lookup plain_source) (delay_lookup source);
  List.iter (fun (name, _) ->
    Alcotest.(check string) (name ^ " keeps its ordinary C body with metadata")
      (function_body plain_source name) (function_body source name)
  ) (functions after);
  check_contains "generic map still applies a callback" (function_body source "map") "rz_apply1(";
  check_contains "cloned map still calls boxed formula" (function_body source clone_name) "rz_call(rizz_formula, 2,";
  check_contains "cloned thunk still constructs a PAP" (function_body source thunk_name)
    ("rz_lift_c_fun(" ^ mangle clone_name ^ ", 2,");
  (* Without certified formulas even the positive candidate must stay generic. *)
  let after, targets = specialize_with_metadata ~eligible:S.empty before in
  check_eq_program "empty eligibility set" before after;
  check_targets "empty eligibility set has no certificates" [] targets

let check_rejected_map message map_source =
  let source = map_source ^ formula_and_caller ^ keep_caller in
  let before, eligible = final_rc source in
  Alcotest.(check bool) "formula still eligible" true (S.mem "formula" eligible);
  let after, targets = specialize_with_metadata ~eligible before in
  check_eq_program message before after;
  check_targets (message ^ ": no certificates") [] targets;
  check_tail_metadata (with_temp_c (Rizzoc__Backend_c.emit_c_code ~tail_replacement_targets:targets after)) [];
  check_tail_metadata (compile_c ~scalar_continuations_mode:Rizzoc.Scalar_continuations_int source) []

let test_wrong_map () =
  check_rejected_map "extra callback application" {|
fun map f s =
    match s with
    | x :: xs -> f (f x) :: (map f |> xs)
|}

let test_wrong_thunk () =
  (* The callback is still transferred to map and map's outer body still
     constructs a Delay, but its thunk continues through a different function. *)
  check_rejected_map "thunk does not return a PAP of this map" {|
fun next f s =
    match s with
    | x :: xs -> f x :: (next f |> xs)
fun map f s =
    match s with
    | x :: xs -> f x :: (next f |> xs)
|}

let metadata_rows source =
  String.split_on_char '\n' (delay_lookup source)
  |> List.filter (fun line -> String.starts_with ~prefix:"if (fn == " (String.trim line))

let test_rejected_certificates () =
  let before, eligible = final_rc rejected_source in
  Alcotest.(check bool) "formula remains eligible without the positive caller" true (S.mem "formula" eligible);
  let after, targets = specialize_with_metadata ~eligible before in
  check_eq_program "all rejected callers stay generic" before after;
  check_targets "all rejected callers have no certificates" [] targets;
  let off = compile_c ~scalar_continuations_mode:Rizzoc.Scalar_continuations_off rejected_source in
  let int_mode = compile_c ~scalar_continuations_mode:Rizzoc.Scalar_continuations_int rejected_source in
  check_tail_metadata int_mode [];
  Alcotest.(check string) "scalar int generates the same C for rejected callers" off int_mode

let test_multiple_formulas () =
  let source = generic_map ^ formula_and_caller ^ {|
fun difference cap x : Int -> Int -> Int = cap - x
fun caller2 cap s = map (difference cap) s
@effectful fun scalar_test_keep _ = 0
fun entry _ = scalar_test_keep (caller, caller2)
|} in
  Rizzoc.Utilities.new_name_reset ();
  let before, eligible = final_rc source in
  let after, targets = specialize_with_metadata ~eligible before in
  let clone_target caller formula =
    let clone = match function_named caller after with
      | Fun (_, FnLet (_, RCall (clone, _), FnRet _))
        when not (List.mem_assoc clone (functions before)) -> clone
      | _ -> Alcotest.failf "%s must call a cloned map" caller in
    let rec find_thunk found_formula = function
      | FnLet (_, RCall (callee, _), rest) when callee = formula -> find_thunk true rest
      | FnLet (_, RPartialApp (thunk, _), _) when found_formula -> thunk
      | FnLet (_, _, rest) | FnDec (_, rest) | FnInc (_, rest) -> find_thunk found_formula rest
      | _ -> Alcotest.failf "%s must call %s and construct a cloned thunk" clone formula in
    let thunk = match function_named clone after with
      | Fun (_, FnCase (_, success :: _)) -> find_thunk false success.body
      | _ -> Alcotest.failf "missing success case for %s" clone in
    Alcotest.(check bool) "thunk is newly declared" true (not (List.mem_assoc thunk (functions before)));
    (match function_named thunk after with
     | Fun (_, FnLet (_, RPartialApp (target, _), _)) -> Alcotest.(check string) "thunk returns its own clone" clone target
     | _ -> Alcotest.failf "invalid cloned thunk %s" thunk);
    thunk, formula
  in
  let first = clone_target "caller" "formula" in
  let second = clone_target "caller2" "difference" in
  Alcotest.(check bool) "different formulas use distinct thunks" true (fst first <> fst second);
  check_targets "each new thunk maps to its own formula" [first; second] targets;
  check_tail_metadata (with_temp_c (Rizzoc__Backend_c.emit_c_code ~tail_replacement_targets:targets after)) targets;
  check_tail_metadata (compile_c ~scalar_continuations_mode:Rizzoc.Scalar_continuations_int source) targets

let test_compiler_modes () =
  let compile ?scalar_continuations_mode () = compile_c ?scalar_continuations_mode positive_source in
  let off = compile ~scalar_continuations_mode:Rizzoc.Scalar_continuations_off () in
  let int_mode = compile ~scalar_continuations_mode:Rizzoc.Scalar_continuations_int () in
  let off_rows = metadata_rows off in
  let int_rows = metadata_rows int_mode in
  Alcotest.(check int) "off retains original thunk and wrapper metadata" 2 (List.length off_rows);
  Alcotest.(check int) "int adds Delay metadata for the cloned thunk" 3 (List.length int_rows);
  List.iter (fun row -> Alcotest.(check bool) "original Delay metadata row preserved" true (List.mem row int_rows)) off_rows;
  check_tail_metadata off [];
  Rizzoc.Utilities.new_name_reset ();
  let before, eligible = final_rc positive_source in
  let _, targets = specialize_with_metadata ~eligible before in
  Alcotest.(check int) "positive fixture has one certificate" 1 (List.length targets);
  check_tail_metadata int_mode targets;

  (* Explicit compiler arguments must override the environment. Compare the
     implicit mode as well, without altering the test runner's environment. *)
  (match Sys.getenv_opt "RIZZO_SCALAR_CONTINUATIONS" with
   | None | Some "off" ->
       Alcotest.(check string) "implicit off generates the same C as explicit off" off (compile ())
   | Some "int" ->
       Alcotest.(check string) "environment int generates the same C as explicit int" int_mode (compile ())
   | Some _ -> ());
  Alcotest.(check bool) "off spelling" true
    (Rizzoc.scalar_continuations_mode_of_string "off" = Rizzoc.Scalar_continuations_off);
  Alcotest.(check bool) "int spelling" true
    (Rizzoc.scalar_continuations_mode_of_string "int" = Rizzoc.Scalar_continuations_int)

let tests = [
  Alcotest.test_case "fresh scalar callback and generic fallback paths" `Quick test_specialization;
  Alcotest.test_case "wrong generic map body" `Quick test_wrong_map;
  Alcotest.test_case "wrong Delay continuation target" `Quick test_wrong_thunk;
  Alcotest.test_case "rejected callers have no tail replacement certificates" `Quick test_rejected_certificates;
  Alcotest.test_case "separate scalar formulas have separate certificates" `Quick test_multiple_formulas;
  Alcotest.test_case "scalar continuation compiler modes" `Quick test_compiler_modes;
]
