module Refcount_core = Refcount_private.Refcount_core
open Refcount_core

let standard_indent = 4

let c_string_literal s =
  let buffer = Buffer.create (String.length s + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (fun ch ->
      match ch with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | c ->
          let code = Char.code c in
          if code < 32 || code > 126
          then Buffer.add_string buffer (Printf.sprintf "\\%03o" code)
          else Buffer.add_char buffer c)
    s;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

let make_fun_decl ?ending:(e = " {\n") name  = 
  Printf.sprintf "rz_box_t %s(size_t _, rz_box_t* args)%s" name e 
  (* TODO: see if we can remove the num_args (the first param) from the method signature *)

let rec collect_string_consts (RefProg{functions; globals}: program) = 
  let strs = 
    List.concat_map (fun (_, (Fun (_, b))) -> collect_string_consts_fn b) functions
    @ List.concat_map (fun (_, body) -> collect_string_consts_fn body) globals
  in
  let module M = Map.Make(String) in
  let seen = ref M.empty in
  List.iter (fun (_, (str, var_name)) -> seen := M.add str var_name !seen) strs;
  M.to_list !seen

and collect_string_consts_fn (fn: Refcount_core.fn_body) = match fn with
  | FnRet x -> collect_primitive_string_const x 
    |> Option.map (fun a -> [a])
    |> Option.value ~default:[]
  | FnLet (_, e, f) -> (collect_string_consts_fn f) @ (collect_string_consts_expr e)
  | FnCase (_, cases) -> List.concat_map (fun { body; _ } -> collect_string_consts_fn body) cases
  | FnDec (_, rest) | FnInc (_, rest)  -> collect_string_consts_fn rest
and collect_string_consts_expr rexpr = match rexpr with
  | RConst c -> collect_primitive_string_const (Const c) 
    |> Option.map (fun a -> [a])
    |> Option.value ~default:[]
  | RCall (_, args) -> List.filter_map collect_primitive_string_const args
  | RCtor Ctor {tag = _; fields } -> List.filter_map collect_primitive_string_const fields
  | RPartialApp (_, args) -> List.filter_map collect_primitive_string_const args
  | RVarApp (_, arg) -> collect_primitive_string_const arg
    |> Option.map (fun a -> [a])
    |> Option.value ~default:[]
  | RCtor Signal {head; tail} -> List.filter_map collect_primitive_string_const [head; tail]
  | RReuse (_, Signal {head;tail}) -> List.filter_map collect_primitive_string_const [head; tail]
  | RReuse (_, Ctor {fields; _}) -> List.filter_map collect_primitive_string_const fields
  | RProj _ | RReset _ -> []
and collect_primitive_string_const p = match p with
  | Const (CString x as c) -> Some (c, (x, Utilities.new_name "rz_string_lit"))
  | _ -> None


let emit_c_code ?(perceus_drop = false) ?(perceus_stores = false)
    ?(fused_transfer = false) ?(callback_fusion = false)
    ?(typed_helpers = Collections.StringSet.empty) ?(tail_replacement_targets = [])
    (RefProg{functions; globals} as p:program) (filename:string) =
  let module M = Map.Make(String) in
  let module S = Set.Make(String) in
  let builtin_arity_map =
    Rizzo_builtins.builtins
    |> List.filter_map (fun ({ name; param_ownership; _ } : Rizzo_builtins.builtin_info) ->
        Option.map (fun ownerships -> (name, List.length ownerships)) param_ownership)
    |> M.of_list
  in
  let arity_map =
    M.of_list (List.map (fun (name, Fun (params, _)) -> (name, List.length params)) functions)
    |> M.union (fun key _ _ -> failwith (Printf.sprintf "Duplicate function name %s" key)) builtin_arity_map
  in

  (* Only transfer ownership across a contiguous sequence of projections and
     their immediate increments, followed by the last use of the owner. A
     projection whose increment was omitted for an immediate value contributes
     no bit to the transfer mask. *)
  let global_names = S.of_list
      (List.map (fun ({name; _} : Rizzo_builtins.builtin_info) -> name) Rizzo_builtins.builtins
       @ List.map fst globals) in
  let uses_primitive owner = function Var x -> x = owner | Const _ -> false in
  let uses_ctor owner = function
    | Ctor {fields; _} -> List.exists (uses_primitive owner) fields
    | Signal {head; tail} -> uses_primitive owner head || uses_primitive owner tail
  in
  let uses_rhs owner = function
    | RConst _ -> false
    | RCall (f, args) | RPartialApp (f, args) ->
        f = owner || List.exists (uses_primitive owner) args
    | RVarApp (f, arg) -> f = owner || uses_primitive owner arg
    | RProj (_, x) | RReset x -> x = owner
    | RCtor ctor -> uses_ctor owner ctor
    | RReuse (x, ctor) -> x = owner || uses_ctor owner ctor
  in
  let rec uses_owner owner = function
    | FnRet value -> uses_primitive owner value
    | FnLet (x, rhs, rest) -> x = owner || uses_rhs owner rhs || uses_owner owner rest
    | FnCase (x, arms) -> x = owner || List.exists (fun { body; _ } -> uses_owner owner body) arms
    | FnInc (x, rest) | FnDec (x, rest) -> x = owner || uses_owner owner rest
  in
  let perceus_site fn =
    match fn with
    | FnLet (_, RProj (_, owner), _)
      when not (S.mem owner global_names || M.mem owner arity_map)
           && Option.is_none (int_of_string_opt owner) ->
        let rec collect seen mask projections increments = function
          | FnLet (child, RProj (index, parent), rest)
            when parent = owner && child <> owner && index >= 0 && index < 64 ->
              let bit = Int64.shift_left 1L index in
              if Int64.logand seen bit <> 0L then None
              else
                let seen = Int64.logor seen bit in
                let projections = (child, index) :: projections in
                (match rest with
                 | FnInc (x, rest) when x = child && Option.is_none (int_of_string_opt x) ->
                     collect seen (Int64.logor mask bit) projections (child :: increments) rest
                 | _ -> collect seen mask projections increments rest)
          | FnDec (x, rest) when x = owner && mask <> 0L && not (uses_owner owner rest) ->
              Some (owner, mask, List.rev projections, List.rev increments, None, rest)
          | FnLet (token, RReset x, rest)
            when x = owner && token <> owner && mask <> 0L && not (uses_owner owner rest) ->
              Some (owner, mask, List.rev projections, List.rev increments, Some token, rest)
          | _ -> None
        in
        collect 0L 0L [] [] fn
    | _ -> None
  in

  (* The reset token must reach one ordinary reuse without escaping. Track
     unchanged transferred projections independently; the exact reuse node
     identifies the consumer, even if another scope uses the same name. *)
  let preserving_reuse_site token mask projections rest =
    let names = List.map fst projections in
    if List.mem token names || List.length names <> S.cardinal (S.of_list names) then None
    else
      let candidates = List.filter (fun (child, index) ->
        not (M.mem child arity_map || S.mem child global_names)
        && Int64.logand mask (Int64.shift_left 1L index) <> 0L
      ) projections in
      let rec find candidates = function
        | FnLet (x, RReuse (n, (Ctor { fields; _ } as ctor)), after) as site
          when n = token && x <> token && not (uses_ctor token ctor)
               && not (uses_owner token after) ->
            let count = List.length fields in
            if count = 0 || count > 64 then None
            else
              let retained = List.fold_left (fun retained (child, index) ->
                if List.nth_opt fields index = Some (Var child)
                then Int64.logor retained (Int64.shift_left 1L index)
                else retained
              ) 0L candidates in
              if retained = 0L then None else Some (site, retained)
        | FnRet _ | FnCase _ | FnLet (_, (RReset _ | RReuse _), _) -> None
        | FnLet (x, rhs, next) when x <> token && not (uses_rhs token rhs) ->
            find (List.filter (fun (child, _) -> x <> child && not (uses_rhs child rhs)) candidates) next
        | (FnInc (x, next) | FnDec (x, next)) when x <> token ->
            find (List.filter (fun (child, _) -> x <> child) candidates) next
        | _ -> None
      in
      find candidates rest
  in

  (* Keep recursive direct calls on the boxed path to avoid increasing their
     stack frames. A partial application creates a closure, not a call. *)
  let rec direct_calls calls = function
    | FnLet (_, RCall (f, _), rest) -> direct_calls (S.add f calls) rest
    | FnLet (_, _, rest) | FnDec (_, rest) | FnInc (_, rest) -> direct_calls calls rest
    | FnCase (_, branches) ->
        List.fold_left (fun acc { body; _ } -> direct_calls acc body) calls branches
    | FnRet _ -> calls
  in
  let generated = List.fold_left (fun acc (name, _) -> S.add name acc) S.empty functions in
  let call_graph = functions
    |> List.map (fun (name, Fun (_, body)) -> (name, S.inter generated (direct_calls S.empty body)))
    |> M.of_list
  in
  let reverse_graph = M.fold (fun caller callees graph ->
    S.fold (fun callee graph -> M.update callee (Option.map (S.add caller)) graph) callees graph
  ) call_graph (M.map (fun _ -> S.empty) call_graph) in
  (* Two depth-first passes identify strongly connected components. Only
     multi-function components and singleton self-calls are cyclic. *)
  let rec visit graph seen order name =
    if S.mem name !seen then order
    else (
      seen := S.add name !seen;
      name :: S.fold (fun callee acc -> visit graph seen acc callee) (M.find name graph) order
    )
  in
  let seen = ref S.empty in
  let order = M.fold (fun name _ acc -> visit call_graph seen acc name) call_graph [] in
  seen := S.empty;
  let cyclic = List.fold_left (fun acc name ->
    match visit reverse_graph seen [] name with
    | [] -> acc
    | [f] when not (S.mem f (M.find f call_graph)) -> acc
    | component -> List.fold_left (fun acc f -> S.add f acc) acc component
  ) S.empty order in

  (* A destination can only be passed to a result which is returned unchanged.
     In particular, decrements after its creation must not consume the result. *)
  let rec returns_result var = function
    | FnRet (Var x) -> x = var
    | FnDec (x, rest) when x <> var -> returns_result var rest
    | _ -> false
  in
  let destination_expr eligible = function
    | RCtor (Signal _) | RReuse (_, Signal _) -> true
    | RCall (f, _) -> S.mem f eligible
    | _ -> false
  in
  let rec has_destination eligible = function
    | FnLet (var, e, rest) ->
        (returns_result var rest && destination_expr eligible e)
        || has_destination eligible rest
    | FnCase (_, branches) ->
        List.exists (fun { body; _ } -> has_destination eligible body) branches
    | FnDec (_, rest) | FnInc (_, rest) -> has_destination eligible rest
    | FnRet _ -> false
  in
  (* Start with direct constructors/reuses and include terminal direct callers
     until no other generated function can reach a destination site. *)
  let rec find_eligible eligible =
    let next = List.fold_left (fun acc (name, Fun (_, body)) ->
      if not (S.mem name cyclic) && has_destination eligible body then S.add name acc else acc
    ) eligible functions in
    if S.equal eligible next then eligible else find_eligible next
  in
  let eligible = find_eligible S.empty in

  (* Recognize only the exact final RC bodies that apply their first
     parameter to their second and return the result without RC operations. *)
  let rec find_adapters adapters =
    let next = List.fold_left (fun acc (name, Fun (params, body)) ->
      match params, body with
      | [f; x], FnLet (result, rhs, FnRet (Var returned))
        when f <> x && result <> f && result <> x && returned = result ->
          (match rhs with
           | RVarApp (callee, Var arg) when callee = f && arg = x -> S.add name acc
           | RCall (callee, [Var first; Var second])
             when first = f && second = x && S.mem callee adapters -> S.add name acc
           | _ -> acc)
      | _ -> acc
    ) adapters functions in
    if S.equal adapters next then adapters else find_adapters next
  in
  let adapters = find_adapters S.empty in
  
  let mangle s =
    if String.contains s '\''
    then (^) "_rizz_" (String.map (function '\'' -> '_' | c -> c) s)
    else (^) "rizz_" s in

  (* Track local binding identities by their emitted C names. A repeated or
     colliding binding is not eligible for either fusion. The case facts
     describe only the current binding, not other values with the same name. *)
  let local_name name =
    not (S.mem name global_names || M.mem name arity_map)
    && Option.is_none (int_of_string_opt name) in
  let stable_local locals name =
    local_name name && M.find_opt (mangle name) locals = Some (Some name) in
  let fresh_local locals name =
    local_name name && not (M.mem (mangle name) locals) in
  let bind_local locals name =
    M.update (mangle name) (function None -> Some (Some name) | Some _ -> Some None) locals in
  let bind_facts facts name = S.filter (fun x -> mangle x <> mangle name) facts in
  let rhs_facts facts = function
    | RProj _ -> facts
    | rhs -> S.filter (fun x -> not (uses_rhs x rhs)) facts in

  (* Certify only final RC bodies that construct a PAP with one owned
     capture and return it unchanged. RC insertion wraps partial application
     targets with borrowed parameters in all-owned entries, so the target of
     an actual RPartialApp accepts both arguments owned. The lookup is used
     only when the thunk's second argument is RZ_UNIT (an immediate), making
     an optional decrement of that argument a no-op. *)
  let delay_fusion_targets =
    let global_bindings =
      List.map fst functions @ List.map fst globals @ ["console"; "keyboard"] in
    let c_name_counts = List.fold_left (fun counts name ->
      M.update (mangle name) (function None -> Some 1 | Some n -> Some (n + 1)) counts
    ) M.empty global_bindings in
    let delay_local name =
      local_name name && not (M.mem (mangle name) c_name_counts) in
    let distinct_params capture unit_arg =
      delay_local capture && delay_local unit_arg && mangle capture <> mangle unit_arg in
    let binary_functions = List.fold_left (fun acc (name, Fun (params, _)) ->
      match params with
      | [capture; unit_arg]
        when distinct_params capture unit_arg
             && not (S.mem name global_names)
             && M.find_opt (mangle name) c_name_counts = Some 1 ->
          S.add name acc
      | _ -> acc
    ) S.empty functions in
    let returns_thunk_result result unit_arg = function
      | FnRet (Var returned) -> returned = result
      | FnDec (arg, FnRet (Var returned)) -> arg = unit_arg && returned = result
      | _ -> false
    in
    let rec find_targets targets =
      let next = List.fold_left (fun acc (name, Fun (params, body)) ->
        match params, body with
        | [capture; unit_arg], FnLet (result, rhs, rest)
          when S.mem name binary_functions && delay_local result
               && mangle result <> mangle capture && mangle result <> mangle unit_arg
               && returns_thunk_result result unit_arg rest ->
            (match rhs with
             | RPartialApp (target, [Var arg])
               when arg = capture && S.mem target binary_functions ->
                 M.add name target acc
             | RCall (callee, [Var first; Var second])
               when first = capture && second = unit_arg ->
                 (match M.find_opt callee targets with
                  | Some target -> M.add name target acc
                  | None -> acc)
             | _ -> acc)
        | _ -> acc
      ) targets functions in
      if M.equal String.equal targets next then targets else find_targets next
    in
    find_targets M.empty
  in

  let fused_site locals facts (owner, mask, projections, increments, token, _) =
    let children = List.map fst projections in
    fused_transfer && mask = 3L && List.length children = 2
    && increments = children && S.mem owner facts && stable_local locals owner
    && List.for_all (fresh_local locals) children
    && S.cardinal (S.of_list (List.map mangle children)) = 2
    && (match token with
        | None -> true
        | Some name -> fresh_local locals name && not (List.mem (mangle name) (List.map mangle children)))
  in
  let callback_site locals = function
    | FnInc (f, FnLet (p, RVarApp (callee, Var a), rest))
      when callback_fusion && f = callee && f <> a
           && stable_local locals f && stable_local locals a && fresh_local locals p ->
        (match rest with
         | FnLet (r, RVarApp (intermediate, Var b), after)
           when intermediate = p && b <> f && b <> a && stable_local locals b
                && fresh_local (bind_local locals p) r && not (uses_owner p after) ->
             Some (f, a, Some b, r, after)
         | _ -> Some (f, a, None, p, rest))
    | _ -> None
  in
  (* All source bindings have a rizz_ or _rizz_ prefix. This separate
     namespace and monotonic counter keep generated owner pointers distinct. *)
  let fused_owner_counter = ref 0 in
  let fresh_fused_owner () =
    incr fused_owner_counter;
    Printf.sprintf "rz_fused_owner_%d" !fused_owner_counter in

  let raw_name name = "rz_raw_" ^ mangle name in
  let raw_functions =
    List.filter (fun (name, _) -> Collections.StringSet.mem name typed_helpers) functions
  in
  let raw_decl name params =
    let parameters =
      match params with
      | [] -> "void"
      | _ -> String.concat ", " (List.map (fun p -> "int64_t " ^ mangle p) params)
    in
    Printf.sprintf "static int64_t %s(%s)" (raw_name name) parameters
  in
  let raw_primitive = function
    | Var name -> mangle name
    | Const (CInt i) ->
        let n = Int64.of_int i in
        if i < 0 then Printf.sprintf "(-INT64_C(%Ld))" (Int64.neg n)
        else Printf.sprintf "INT64_C(%Ld)" n
    | _ -> assert false
  in
  let raw_expr = function
    | RConst (CInt _ as c) -> raw_primitive (Const c)
    | RCall (name, args) ->
        (match Typed_backend.arithmetic_operator name, args with
         | Some op, [lhs; rhs] ->
             Printf.sprintf "((int64_t)%s %s (int64_t)%s)"
               (raw_primitive lhs) op (raw_primitive rhs)
         | None, _ when Collections.StringSet.mem name typed_helpers ->
             Printf.sprintf "%s(%s)" (raw_name name)
               (String.concat ", " (List.map raw_primitive args))
         | _ -> assert false)
    | _ -> assert false
  in

  let builtin_c_name name =
    if M.mem name builtin_arity_map then Printf.sprintf "rz_builtin_%s" name 
    else (mangle name)
  in
  let out_file = open_out filename in
  let write ?(indent = 0) out = output_string out_file ((String.make indent ' ') ^ out) in

  let string_consts = Utilities.new_name_reset (); collect_string_consts p in

  let rec emit_program (RefProg{functions; globals}:program) : unit = 
    if not (S.is_empty adapters) then
      write "#if defined(RZ_HEAP_DESTINATION) && defined(RZ_HEAP_DESTINATION_HO) && RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO\n#define RZ_DESTINATION_HO_ADAPTERS 1\n#endif\n";
    if not (M.is_empty delay_fusion_targets) then
      write "#if defined(RZ_HEAP_DELAY_FUSION) && RZ_HEAP_DELAY_FUSION\n#define RZ_DELAY_FUSION_METADATA 1\n#endif\n";
    if tail_replacement_targets <> [] then
      write "#if defined(RZ_HEAP_DESTINATION) && RZ_HEAP_DESTINATION && defined(RZ_HEAP_TAIL_REPLACEMENT) && RZ_HEAP_TAIL_REPLACEMENT\n#define RZ_TAIL_REPLACEMENT_METADATA 1\n#endif\n";
    write "#include \"rizzo.h\"\n";
    write "\n";

    write (Printf.sprintf "static rz_box_t %s;\n" (mangle "console"));
    write (Printf.sprintf "static rz_box_t %s;\n\n" (mangle "keyboard"));

    string_consts 
    |> List.iter (fun ((str_lit, name)) -> write @@ Printf.sprintf "static char* %s = %s;\n" name (c_string_literal str_lit));
    write "\n";

    (* forward declare functions *)
    List.iter (fun (name, _) -> write @@ make_fun_decl ~ending:";\n" (mangle name)) functions;
    write "\n";

    if not (S.is_empty adapters) then (
      write "#if RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO\n";
      write "static bool rz_destination_is_adapter(rz_fun *fn) {\n";
      write ~indent:standard_indent
        ("return " ^ String.concat " || " (List.map (fun name -> "fn == " ^ mangle name) (S.elements adapters)) ^ ";\n");
      write "}\n#endif\n\n"
    );
    if not (M.is_empty delay_fusion_targets) then (
      write "#if defined(RZ_HEAP_DELAY_FUSION) && RZ_HEAP_DELAY_FUSION\n";
      write "static rz_fun *rz_delay_fusion_target(rz_fun *fn) {\n";
      M.iter (fun name target ->
        write ~indent:standard_indent (Printf.sprintf "if (fn == %s) return %s;\n" (mangle name) (mangle target))
      ) delay_fusion_targets;
      write ~indent:standard_indent "return NULL;\n";
      write "}\n#endif\n"
    );

    if tail_replacement_targets <> [] then (
      write "#if defined(RZ_HEAP_DESTINATION) && RZ_HEAP_DESTINATION && defined(RZ_HEAP_TAIL_REPLACEMENT) && RZ_HEAP_TAIL_REPLACEMENT\n";
      write "static rz_fun *rz_tail_replacement_formula(rz_fun *fn) {\n";
      List.iter (fun (thunk, formula) ->
        write ~indent:standard_indent (Printf.sprintf "if (fn == %s) return %s;\n" (mangle thunk) (mangle formula))
      ) tail_replacement_targets;
      write ~indent:standard_indent "return NULL;\n";
      write "}\n#endif\n"
    );

    declare_globals globals;

    List.iter (fun (name, Fun (params, _)) ->
      write (raw_decl name params ^ ";\n")
    ) raw_functions;
    List.iter emit_raw_fn raw_functions;

    List.iter emit_fn functions;
    let entry_name = mangle "entry" in
    match List.assoc_opt "entry" functions with
    | Some _ -> 
      write ("int main() {\n"
           ^ "    rz_init_rizzo();\n");
      write (Printf.sprintf "%s = rz_make_int(RZ_CHANNEL_CONSOLE_IN);\n" (mangle "console")) ~indent:standard_indent;
      write (Printf.sprintf "%s = rz_make_int(RZ_CHANNEL_KEYBOARD_IN);\n" (mangle "keyboard")) ~indent:standard_indent;
      
      init_globals globals;
      
      write (
        Printf.sprintf 
        "    rz_box_t res = rz_call(%s, 1, (rz_box_t[]){ RZ_UNIT });\n" entry_name (* TODO: notice, should we have this line here?*)
      ^ "#ifdef __RZ_DEBUG_INFO\n"
      ^ "    printf(\"result: \"); rz_print_box(res); printf(\"\\n\"); \n"
      ^ "#endif\n"
      ^ "    return rz_unbox_int(res);\n}\n")
    | None -> failwith "No entry point found"
  and declare_globals (globals: (string * Refcount_core.fn_body) list) : unit = 
    List.iter (fun (name, _) ->
      write (Printf.sprintf "static rz_box_t %s;\n" (mangle name))
    ) globals
  and init_globals (globals: (string * Refcount_core.fn_body) list) : unit = 
    List.iter (fun (name, body) -> 
      emit_fn_body ~return_to:(Some name) 4 body; write "\n";
    ) globals
  and emit_raw_fn (name, Fun (params, body)) : unit =
    write (raw_decl name params ^ " {\n");
    let rec emit = function
      | FnRet p -> write ~indent:standard_indent (Printf.sprintf "return %s;\n" (raw_primitive p))
      | FnLet (name, rhs, rest) ->
          write ~indent:standard_indent
            (Printf.sprintf "int64_t %s = %s;\n" (mangle name) (raw_expr rhs));
          emit rest
      | FnInc (_, rest) | FnDec (_, rest) -> emit rest
      | FnCase _ -> assert false
    in
    emit body;
    write "}\n\n"
  and emit_fn (name, Fun (params, body)) : unit = 
    write (make_fun_decl (mangle name));
    let destination = S.mem name eligible in
    if destination then (
      write "#if RZ_HEAP_DESTINATION\n";
      write ~indent:standard_indent
        (Printf.sprintf "rz_destination_t *rz_dest = rz_destination_claim(%s);\n" (mangle name));
      write "#endif\n"
    );
    if Collections.StringSet.mem name typed_helpers then (
      let kinds = List.mapi (fun i _ -> Printf.sprintf "rz_box_kind(args[%d]) == RZ_BOX_INT" i) params in
      let guard = String.concat " && " (Printf.sprintf "_ == %d" (List.length params) :: kinds) in
      let args = List.mapi (fun i _ -> Printf.sprintf "rz_unbox_int(args[%d])" i) params in
      write ~indent:standard_indent (Printf.sprintf "if (%s) {\n" guard);
      write ~indent:(2 * standard_indent)
        (Printf.sprintf "return rz_make_int(%s(%s));\n" (raw_name name) (String.concat ", " args));
      write ~indent:standard_indent "}\n"
    );
    List.iteri (fun i param ->
      write ~indent:standard_indent (Printf.sprintf "rz_box_t %s = args[%d];\n" (mangle param) i)
    ) params;
    let locals = List.fold_left bind_local M.empty params in
    emit_fn_body ~destination ~locals standard_indent body;
    write "}\n\n"
  and emit_fn_body ?return_to:(return_to = None) ?(destination = false) ?(preserving_reuse = None)
      ?(locals = M.empty) ?(facts = S.empty) indent fn =
    let emit_fn_body ?(preserving_reuse = preserving_reuse) ?(locals = locals) ?(facts = facts) =
      emit_fn_body ~return_to ~destination ~preserving_reuse ~locals ~facts in
    let transfer =
      if (perceus_drop || fused_transfer) && return_to = None then
        Option.bind (perceus_site fn) (fun site ->
          let fused = fused_site locals facts site in
          if fused || perceus_drop then Some (site, fused) else None)
      else None in
    match transfer, callback_site locals fn, fn with
    | Some ((owner, mask, projections, increments, token, rest), fused), _, _ ->
      List.iter (fun (child, index) ->
        write ~indent (Printf.sprintf "rz_box_t %s = " (mangle child));
        emit_rexpr (RProj (index, owner)); write ";\n"
      ) projections;
      let indent_inner = indent + standard_indent in
      let emit_increments indent =
        List.iter (fun child ->
          write ~indent (Printf.sprintf "rz_refcount_inc_box(%s);\n" (mangle child))
        ) increments in
      let emit_ordinary_consume indent =
        match token with
        | None -> write ~indent (Printf.sprintf "rz_refcount_dec_box(%s);\n" (mangle owner))
        | Some token ->
            write ~indent (Printf.sprintf "%s = " (mangle token));
            emit_rexpr (RReset owner); write ";\n" in
      Option.iter (fun token -> write ~indent (Printf.sprintf "rz_box_t %s;\n" (mangle token))) token;
      if fused then (
        let ptr = fresh_fused_owner () in
        let owner = mangle owner in
        let indent_transfer = indent_inner + standard_indent in
        write ~indent (Printf.sprintf "rz_object_t *%s = rz_unbox_ptr(%s);\n" ptr owner);
        write ~indent (Printf.sprintf
          "if (%s.kind == RZ_BOX_PTR && %s != NULL && %s->header.obj_type == RZ_OBJECT && %s->header.num_fields == 2 && %s->header.refcount > 0) {\n"
          owner ptr ptr ptr ptr);
        write ~indent:indent_inner (Printf.sprintf "if (%s->header.refcount == 1) {\n" ptr);
        (match token with
         | Some token -> write ~indent:indent_transfer (Printf.sprintf "%s = %s;\n" (mangle token) owner)
         | None ->
             write ~indent:indent_transfer (Printf.sprintf "%s->header.refcount = 0;\n" ptr);
             write ~indent:indent_transfer (Printf.sprintf "rz_free(%s);\n" ptr));
        write ~indent:indent_inner "} else {\n";
        emit_increments indent_transfer;
        write ~indent:indent_transfer (Printf.sprintf "--%s->header.refcount;\n" ptr);
        Option.iter (fun token -> write ~indent:indent_transfer (Printf.sprintf "%s = rz_make_ptr(NULL);\n" (mangle token))) token;
        write ~indent:indent_inner "}\n";
        write ~indent "} else {\n"
      ) else (
        let attempt keep_storage = Printf.sprintf "rz_perceus_try_drop(%s, UINT64_C(0x%Lx), %s)"
            (mangle owner) mask (if keep_storage then "true" else "false") in
        (match token with
         | None -> write ~indent (Printf.sprintf "if (!%s) {\n" (attempt false))
         | Some token ->
             write ~indent (Printf.sprintf "if (%s) {\n" (attempt true));
             write ~indent:indent_inner (Printf.sprintf "%s = %s;\n" (mangle token) (mangle owner));
             write ~indent "} else {\n")
      );
      emit_increments indent_inner;
      emit_ordinary_consume indent_inner;
      write ~indent "}\n";
      let preserving_reuse =
        match token with
        | Some token when perceus_stores -> preserving_reuse_site token mask projections rest
        | _ -> preserving_reuse
      in
      let bound = List.map fst projections @ Option.to_list token in
      let locals = List.fold_left bind_local locals bound in
      let facts = List.fold_left bind_facts (S.remove owner facts) bound in
      emit_fn_body ~preserving_reuse ~locals ~facts indent rest
    | None, Some (f, a, b, result, rest), _ ->
      let args = f :: a :: Option.to_list b in
      let helper = if Option.is_some b then "rz_apply2_retained" else "rz_apply1_retained" in
      write ~indent (Printf.sprintf "rz_box_t %s = %s(%s);\n"
        (mangle result) helper (String.concat ", " (List.map mangle args)));
      let locals = bind_local locals result in
      let facts = List.fold_left (fun facts x -> S.remove x facts) facts args in
      emit_fn_body ~locals ~facts:(bind_facts facts result) indent rest
    | None, None, FnRet x ->
      (match return_to with
      | None -> write ~indent (Printf.sprintf "return %s;\n" (emit_primitive x))
      | Some var -> write ~indent (Printf.sprintf "%s = %s;\n" (mangle var) (emit_primitive x)))
    | None, None, FnLet (var, e, body) ->
      let destination_site = destination && returns_result var body && destination_expr eligible e in
      if destination_site then (
        write "#if RZ_HEAP_DESTINATION\n";
        write ~indent (Printf.sprintf "rz_box_t %s = " (mangle var));
        emit_destination_expr e;
        write ";\n";
        write "#else\n"
      );
      write ~indent (Printf.sprintf "rz_box_t %s = " (mangle var));
      let preserving_reuse =
        match preserving_reuse, e with
        | Some (site, mask), RReuse (n, Ctor {tag; fields}) when site == fn ->
            write (Printf.sprintf "rz_make_ptr(rz_reuse_object_preserving(rz_unbox_ptr(%s), %d, %d, UINT64_C(0x%Lx), (rz_box_t[]){%s}))"
              (mangle n) tag (List.length fields) mask (mk_args_string fields));
            None
        | _ -> emit_rexpr e; preserving_reuse
      in
      write ";\n";
      if destination_site then write "#endif\n";
      emit_fn_body ~preserving_reuse ~locals:(bind_local locals var)
        ~facts:(bind_facts (rhs_facts facts e) var) indent body
    | None, None, FnCase (scrutinee, branches) ->
      write ~indent (Printf.sprintf "switch (rz_object_tag(rz_unbox_ptr(%s))) {\n" (mangle scrutinee));
      let indent_inner = indent + standard_indent in
      let default_branch, tagged_branches =
        List.fold_left
          (fun (default_branch, tagged_branches) { tag; num_fields; body } ->
            match tag with
            | Some tag -> (default_branch, (tag, num_fields, body) :: tagged_branches)
            | None ->
                ((match default_branch with
                  | Some _ -> default_branch
                  | None -> Some body), tagged_branches))
          (None, []) branches
      in
      List.rev tagged_branches
      |> List.iter (fun (tag, num_fields, branch_fn) ->
        write ~indent (Printf.sprintf "case %d: {\n" tag);
        let facts = if num_fields = Some 2 && stable_local locals scrutinee
          then S.add scrutinee facts else S.remove scrutinee facts in
        emit_fn_body ~facts indent_inner branch_fn;
        write ~indent:indent_inner "break;\n";
        write ~indent "}\n";
      );
      write ~indent "default: {\n";
      (match default_branch with
      | Some branch_fn ->
          emit_fn_body ~facts:(S.remove scrutinee facts) indent_inner branch_fn;
          write ~indent:indent_inner "break;\n"
      | None ->
          write ~indent:indent_inner "fprintf(stderr, \"Rizzo Runtime error at (%s, %d): unexpected tag %d\", __FILE__, __LINE__,";
          write (Printf.sprintf "rz_object_tag(rz_unbox_ptr(%s)));\n" (mangle scrutinee));
          write ~indent:indent_inner "exit(1);\n");
      write ~indent "}}\n"
    | None, None, FnDec (x, f) ->
      if Option.is_none (int_of_string_opt x) then
        write ~indent (Printf.sprintf "rz_refcount_dec_box(%s);\n" (mangle x));
      emit_fn_body ~facts:(S.remove x facts) indent f
    | None, None, FnInc (x,f) ->
      if Option.is_none (int_of_string_opt x) then
        write ~indent (Printf.sprintf "rz_refcount_inc_box(%s);\n" (mangle x));
      emit_fn_body indent f
  and emit_destination_expr = function
    | RCtor (Signal {head; tail}) ->
        write (Printf.sprintf "rz_destination_signal(rz_dest, %s, %s)"
          (emit_primitive head) (emit_primitive tail))
    | RReuse (n, Signal {head; tail}) ->
        write (Printf.sprintf "rz_destination_reuse_signal(rz_dest, rz_unbox_ptr(%s), %s, %s)"
          (mangle n) (emit_primitive head) (emit_primitive tail))
    | RCall (f, args) ->
        write (Printf.sprintf "rz_call_destination(%s, %d, (rz_box_t[]){%s}, rz_dest)"
          (mangle f) (List.length args) (mk_args_string args))
    | _ -> assert false
  and emit_rexpr e = 
    (* it may be that we are referencing a 'constant'/'global' function, then we have to emit a lift *)
    
    let s = match e with
    | RConst c -> emit_primitive (Const c)
    | RCall ("eq", [p1; p2]) -> Printf.sprintf "rz_eq(%s, %s)" (emit_primitive p1) (emit_primitive p2)
    | RCall ("start_event_loop", _) -> "rz_start_event_loop()"
    | RCall ("console_out_signal", [signal]) -> 
      Printf.sprintf "rz_call(rz_register_output_signal, 1, (rz_box_t[]){%s})" (emit_primitive signal)
    | RCall (f, args) -> 
      Printf.sprintf "rz_call(%s, %d, (rz_box_t[]){%s})" (builtin_c_name f) (List.length args) (mk_args_string args)
    | RCtor Ctor { tag; fields = [] } -> 
      Printf.sprintf "rz_make_ptr(rz_ctor_var(%d, %d))" tag 0
    | RCtor Ctor { tag; fields } -> 
      Printf.sprintf "rz_make_ptr(rz_ctor_var(%d, %d, %s))" tag (List.length fields) (mk_args_string fields)
    | RVarApp (f, x) -> 
      Printf.sprintf "rz_apply1(rz_unbox_ptr(%s), %s)" (mangle f) (emit_primitive x)
    | RPartialApp (f, args) -> (match M.find_opt f arity_map with
        | None -> failwith (Printf.sprintf "Function %s not found in arity map" f)
        | Some arity -> 
          let num_args = List.length args in
          let args = mk_args_string args in
          Printf.sprintf "rz_lift_c_fun(%s, %d, (rz_box_t[]){%s}, %d)" (builtin_c_name f) arity args num_args
      )
    | RProj (i, x) -> Printf.sprintf "rz_object_get_field(rz_unbox_ptr(%s), %d)" (mangle x) i
    | RCtor Signal {head; tail} -> Printf.sprintf "rz_make_ptr_sig(rz_signal_ctor(%s, %s))" (emit_primitive head) (emit_primitive tail)
    | RReset (n) -> Printf.sprintf "rz_make_ptr(rz_reset_object(rz_unbox_ptr(%s)))" (mangle n)
    | RReuse (n, Ctor {tag; fields}) -> 
      Printf.sprintf "rz_make_ptr(rz_reuse_object(rz_unbox_ptr(%s), %d, %d, (rz_box_t[]){%s}))" (mangle n) tag (List.length fields) (mk_args_string fields)
    | RReuse (n, Signal {head; tail}) -> 
      Printf.sprintf "rz_make_ptr_sig(rz_reuse_signal(rz_unbox_ptr(%s), %s, %s))" (mangle n) (emit_primitive head) (emit_primitive tail)
    in write s
  and emit_primitive = function
    | Var x -> as_possible_function_access x []
    | Const CInt i   -> Printf.sprintf "rz_make_int(%d)" i
    | Const CBool true  -> "rz_make_ptr(rz_bool_ctor(true))"
    | Const CBool false -> "rz_make_ptr(rz_bool_ctor(false))"
    | Const CNever   -> "RZ_NEVER"
    | Const (CString s) -> 
      let var_name = List.assoc s string_consts in
      Printf.sprintf "rz_make_str_lit(%s)" var_name
    | Const Ast.CUnit -> "RZ_UNIT"
  and as_possible_function_access name args =
    match M.find_opt name arity_map with
    | None -> mangle name  (* was just a regular name - output as such *)
    | Some arity -> (* was the name of a function - output as such? *)
      match args with
      | [] -> Printf.sprintf "rz_lift_c_fun(%s, %d, NULL, 0)" (builtin_c_name name) arity
      | _ ->
        let num_args = List.length args in
        let args = mk_args_string args in
        Printf.sprintf "rz_lift_c_fun(%s, %d, (rz_box_t[]){%s}, %d)" (builtin_c_name name) arity args num_args
  and mk_args_string args = 
    args
    |> List.map (function 
        | Const _ as e -> emit_primitive e
        | Var arg -> as_possible_function_access arg [])
    |> String.concat ", "
      
  in
  Fun.protect
    ~finally:(fun () -> close_out out_file)
    (fun () -> emit_program p; flush out_file)
  
