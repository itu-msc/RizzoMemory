open Refcount

module M = Collections.StringMap
module S = Collections.StringSet

(* Match final RC, not an alpha-equivalent approximation of a source body.
   Every operation must be accounted for, including the drop order. *)
type statement =
  | Let of string * rexpr
  | Inc of string
  | Dec of string

let linear_body body =
  let rec collect acc = function
    | FnLet (name, rhs, rest) -> collect (Let (name, rhs) :: acc) rest
    | FnInc (name, rest) -> collect (Inc name :: acc) rest
    | FnDec (name, rest) -> collect (Dec name :: acc) rest
    | FnRet value -> Some (List.rev acc, value)
    | FnCase _ -> None
  in
  collect [] body

let make_body statements result =
  List.fold_right
    (fun statement rest ->
      match statement with
      | Let (name, rhs) -> FnLet (name, rhs, rest)
      | Inc name -> FnInc (name, rest)
      | Dec name -> FnDec (name, rest))
    statements (FnRet result)

(* This must agree with Backend_c's spelling of source identifiers. *)
let mangle name =
  if String.contains name '\''
  then "_rizz_" ^ String.map (function '\'' -> '_' | c -> c) name
  else "rizz_" ^ name

let specialize_with_metadata ~eligible (RefProg { functions; globals } as program) =
  if S.is_empty eligible then program, []
  else
    let builtin_names =
      List.map (fun (b : Rizzo_builtins.builtin_info) -> b.name) Rizzo_builtins.builtins
    in
    let global_names = List.map fst functions @ List.map fst globals @ builtin_names in
    let global_counts =
      List.fold_left
        (fun counts name ->
          M.update (mangle name) (function None -> Some 1 | Some n -> Some (n + 1)) counts)
        M.empty global_names
    in
    let definitions = M.of_list functions in
    let unique_global name = M.find_opt (mangle name) global_counts = Some 1 in
    let find name =
      if unique_global name && not (Rizzo_builtins.is_builtin name)
      then M.find_opt name definitions
      else None
    in
    let local name =
      Option.is_none (int_of_string_opt name) && not (M.mem (mangle name) global_counts)
    in
    let distinct_locals names =
      List.for_all local names
      && S.cardinal (S.of_list (List.map mangle names)) = List.length names
    in
    let bindings statements =
      List.filter_map (function Let (name, _) -> Some name | _ -> None) statements
    in
    let stable_formula name =
      S.mem name eligible
      && match find name with
         | Some (Fun ([_; _] as params, body)) ->
             (match linear_body body with
              | Some (statements, _) -> distinct_locals (params @ bindings statements)
              | None -> false)
         | _ -> false
    in
    (* In a valid final RC body, the two drops after the unchanged call and
       the absence of preceding increments certify this wrapper's owned
       parameters and the helper's borrowed parameters. *)
    let formula_of_wrapper name =
      match find name with
      | Some (Fun ([capture; head], body)) ->
          (match linear_body body with
           | Some ([Let (result, RCall (formula, [Var first; Var second]));
                    Dec drop_head; Dec drop_capture], Var returned)
             when first = capture && second = head
                  && drop_head = head && drop_capture = capture && returned = result
                  && distinct_locals [capture; head; result]
                  && stable_formula formula ->
               Some formula
           | _ -> None)
      | _ -> None
    in
    (* The real Delay target is an all-owned adapter. Its leaf transfers
       the first argument directly into a PAP of this same map and has no
       use of the borrowed Unit argument. *)
    let thunk_of_map map_name thunk_name =
      match find thunk_name with
      | Some (Fun ([capture; unit_arg], body)) ->
          (match linear_body body with
           | Some ([Let (result, RCall (leaf, [Var first; Var second])); Dec dropped],
                   Var returned)
             when first = capture && second = unit_arg && dropped = unit_arg
                  && returned = result && distinct_locals [capture; unit_arg; result] ->
               (match find leaf with
                | Some (Fun ([leaf_capture; leaf_unit], leaf_body)) ->
                    (match linear_body leaf_body with
                     | Some ([Let (pap, RPartialApp (target, [Var arg]))], Var returned)
                       when target = map_name && arg = leaf_capture && returned = pap
                            && distinct_locals [leaf_capture; leaf_unit; pap] ->
                         Some (capture, unit_arg, result)
                     | _ -> None)
                | _ -> None)
           | _ -> None)
      | _ -> None
    in
    (* Documented map shape: the signal case has five physical fields, and
       the fallback consumes both owned arguments before match_fail. *)
    let clone_map map_name formula =
      match find map_name with
      | Some (Fun ([capture; source] as params,
                   FnCase (scrutinee,
                     [{ tag = Some 0; num_fields = Some 5; body = success } as arm;
                      { tag = None; num_fields = None; body = failure } as fallback])))
        when scrutinee = source && unique_global "match_fail" ->
          (match linear_body success, linear_body failure with
           | Some ([Let (head, RProj (0, projected));
                    Inc owned_head;
                    (Let (tail, RCtor (Ctor {tag = 2; fields = [Var tail_source]})) as tail_stmt);
                    Inc owned_callback;
                    Let (value, RVarApp (callback, Var argument));
                    Let (pap, RPartialApp (thunk_name, [Var captured]));
                    (Let (delay, RCtor (Ctor {tag = 0; fields = [Var delayed]})) as delay_stmt);
                    (Let (app, RCtor (Ctor {tag = 6; fields = [Var fn; Var input]})) as app_stmt);
                    (Let (signal, RCtor (Signal {head = Var signal_head; tail = Var signal_tail}))
                       as signal_stmt)], Var returned),
             Some ([Dec dropped_source; Dec dropped_capture;
                    Let (error, RCall ("match_fail", [Const (Ast.CString "Non-exhaustive pattern match")]))],
                   Var returned_error)
             when projected = source && owned_head = head && tail_source = source
                  && owned_callback = capture && callback = capture && argument = head
                  && captured = capture && delayed = pap && fn = delay && input = tail
                  && signal_head = value && signal_tail = app && returned = signal
                  && dropped_source = source && dropped_capture = capture && returned_error = error
                  && distinct_locals [capture; source; head; tail; value; pap; delay; app; signal; error] ->
               (match thunk_of_map map_name thunk_name with
                | Some (thunk_capture, unit_arg, thunk_result) ->
                    Some (fun new_map new_thunk ->
                      let success =
                        make_body
                          [Let (head, RProj (0, source)); Inc head; tail_stmt;
                           Let (value, RCall (formula, [Var capture; Var head])); Dec head;
                           Let (pap, RPartialApp (new_thunk, [Var capture]));
                           delay_stmt; app_stmt; signal_stmt]
                          (Var signal)
                      in
                      let map = Fun (params, FnCase (source, [{ arm with body = success }; fallback])) in
                      let thunk = Fun ([thunk_capture; unit_arg],
                        make_body [Let (thunk_result, RPartialApp (new_map, [Var thunk_capture]));
                                   Dec unit_arg] (Var thunk_result))
                      in
                      map, thunk)
                | None -> None)
           | _ -> None)
      | _ -> None
    in
    (* Reserve every emitted binding name, including unrelated locals. A new
       top-level function must not turn an existing variable into a closure
       reference or be shadowed by a local in generated C. *)
    let rec reserve_body names = function
      | FnLet (name, _, rest) -> reserve_body (S.add (mangle name) names) rest
      | FnInc (_, rest) | FnDec (_, rest) -> reserve_body names rest
      | FnCase (_, arms) ->
          List.fold_left (fun names arm -> reserve_body names arm.body) names arms
      | FnRet _ -> names
    in
    let reserved =
      let names = S.of_list (List.map mangle global_names) in
      let names = List.fold_left (fun names (_, Fun (params, body)) ->
        reserve_body (List.fold_left (fun names p -> S.add (mangle p) names) names params) body)
        names functions in
      ref (List.fold_left (fun names (_, body) -> reserve_body names body) names globals)
    in
    let fresh_name base =
      let rec choose i =
        let name = base ^ string_of_int i in
        if S.mem (mangle name) !reserved then choose (i + 1)
        else (reserved := S.add (mangle name) !reserved; name)
      in
      choose 0
    in
    let clones = ref [] in
    let tail_replacement_targets = ref [] in
    let specialize_caller (name, Fun (params, body) as original) =
      match find name, params, linear_body body with
      | Some _, [first; second],
        Some ([Let (pap, RPartialApp (wrapper, [Var capture]));
               Let (result, RCall (map_name, [Var callback; Var source]))], Var returned)
        when first <> second && ((capture = first && source = second)
                                 || (capture = second && source = first))
             && callback = pap && returned = result
             && distinct_locals [first; second; pap; result] ->
          (match formula_of_wrapper wrapper with
           | Some formula ->
               (match clone_map map_name formula with
                | Some build ->
                    let map = fresh_name (map_name ^ "_SCALAR_CONTINUATION") in
                    let thunk = fresh_name (map_name ^ "_SCALAR_CONTINUATION_THUNK") in
                    let map_fn, thunk_fn = build map thunk in
                    clones := (map, map_fn) :: (thunk, thunk_fn) :: !clones;
                    tail_replacement_targets := (thunk, formula) :: !tail_replacement_targets;
                    name, Fun (params, FnLet (result, RCall (map, [Var capture; Var source]),
                                             FnRet (Var result)))
                | None -> original)
           | None -> original)
      | _ -> original
    in
    let functions = List.map specialize_caller functions in
    RefProg { functions = functions @ List.rev !clones; globals },
    List.rev !tail_replacement_targets

let specialize ~eligible program = fst (specialize_with_metadata ~eligible program)
