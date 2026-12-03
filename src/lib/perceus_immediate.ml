open Ast
open Refcount

module M = Collections.StringMap

(* Only record facts about the current boxed representation. In particular,
   a String type does not imply a literal string box. Constructor tags alone
   cannot distinguish tuples from other constructors. *)
type fact =
  | Unknown
  | Immediate
  | Tuple of fact * fact
  | Signal_head of fact

let rec of_type = function
  | TInt | TUnit | TChan _ -> Immediate
  | TTuple (a, b) -> Tuple (of_type a, of_type b)
  | TSignal t -> Signal_head (of_type t)
  | _ -> Unknown

type signature = { parameters : fact list; result : fact }
type binding = Value of fact | Function of signature

(* A duplicated name never supplies provenance. Keep duplicates in the map
   with no associated declaration, so they also mask builtin facts. *)
let unique_map entries =
  List.fold_left
    (fun env (name, value) ->
      M.add name (if M.mem name env then None else Some value) env)
    M.empty entries

let unique_find name env = Option.join (M.find_opt name env)

let top_lets (p : 's Ast.program) =
  List.filter_map
    (function TopLet (name, rhs, _) -> Some (name, rhs) | TopTypeDef _ -> None)
    p

let by_name entries = unique_map (List.map (fun (name, rhs) -> fst name, (name, rhs)) entries)

let original_declarations ~(typed : typed Ast.program) ~(lowered : parsed Ast.program) =
  let typed = top_lets typed and lowered = top_lets lowered in
  if List.map (fun (name, _) -> fst name) typed <> List.map (fun (name, _) -> fst name) lowered then
    M.empty
  else
    List.map2
      (fun (name, rhs) (lowered_name, lowered_rhs) ->
        fst name, (rhs, lowered_name, lowered_rhs))
      typed lowered
    |> unique_map

let rec strip_annotation : type s. s expr -> s expr = function
  | EAnno (rhs, _, _) -> strip_annotation rhs
  | rhs -> rhs

type rc_decl = Rc_function of string list | Rc_global

let parameter_names params =
  List.filter_map (function PVar (name, _) -> Some name | _ -> None) params

let original_binding original transformed decl =
  let typed_rhs, original_name, lowered_rhs = original in
  let transformed_name, transformed_rhs = transformed in
  (* Top-level transformations retain the original name tuple. Lifted
     functions can copy source annotations, but allocate a fresh name tuple. *)
  if original_name != transformed_name then None
  else
    match strip_annotation typed_rhs, lowered_rhs, transformed_rhs, decl with
    | EFun (typed_params, body, _), EFun (lowered_params, _, _),
      EFun (final_params, _, _), Rc_function rc_params
      when List.length typed_params = List.length lowered_params
        && List.length typed_params = List.length final_params
        && List.length final_params = List.length rc_params
        && parameter_names final_params = rc_params
        && Collections.StringSet.cardinal (Collections.StringSet.of_list rc_params)
           = List.length rc_params ->
        let parameters =
          List.map (fun p -> of_type (ann_get_type (pattern_get_ann p))) typed_params
        in
        let result = of_type (ann_get_type (expr_get_ann body)) in
        Some (Function { parameters; result })
    | EFun _, _, _, _ | _, EFun _, _, _ | _, _, EFun _, _ -> None
    | _, _, _, Rc_global ->
        Some (Value (of_type (ann_get_type (expr_get_ann typed_rhs))))
    | _ -> None

let builtin_binding (builtin : Rizzo_builtins.builtin_info) =
  match builtin.typ, builtin.param_ownership with
  | TFun (Cons1 (first, rest), result), Some ownership
    when List.length ownership = 1 + List.length rest ->
      Some (Function { parameters = List.map of_type (first :: rest); result = of_type result })
  | TFun _, _ -> None
  | typ, None -> Some (Value (of_type typ))
  | _, Some _ -> None

let lookup_value env name =
  match M.find_opt name env with Some (Value fact) -> fact | _ -> Unknown

let fact_of_rexpr env = function
  | RConst (CInt _ | CUnit | CString _) -> Immediate
  | RCall (name, args) ->
      (match M.find_opt name env with
      | Some (Function { parameters; result }) when List.length args = List.length parameters -> result
      | _ -> Unknown)
  | RProj (index, name) ->
      (match index, lookup_value env name with
      | 0, Tuple (first, _) | 0, Signal_head first -> first
      | 1, Tuple (_, second) -> second
      | _ -> Unknown)
  | RConst _ | RPartialApp _ | RVarApp _ | RCtor _ | RReset _ | RReuse _ -> Unknown

let rec specialize_body env = function
  | FnRet _ as body -> body
  | FnLet (name, rhs, body) ->
      let fact = fact_of_rexpr env rhs in
      (* Every binding masks the previous fact, including unknown results. *)
      FnLet (name, rhs, specialize_body (M.add name (Value fact) env) body)
  | FnCase (name, arms) ->
      FnCase (name, List.map (fun arm -> { arm with body = specialize_body env arm.body }) arms)
  | FnInc (name, body) ->
      let body = specialize_body env body in
      if lookup_value env name = Immediate then body else FnInc (name, body)
  | FnDec (name, body) ->
      let body = specialize_body env body in
      if lookup_value env name = Immediate then body else FnDec (name, body)

let specialize ~typed ~lowered ~transformed (RefProg { functions; globals }) =
  let originals = original_declarations ~typed ~lowered in
  let transformed = by_name (top_lets transformed) in
  let declarations =
    unique_map
      (List.map (fun (name, Fun (params, _)) -> name, Rc_function params) functions
       @ List.map (fun (name, _) -> name, Rc_global) globals)
  in
  let builtins =
    List.fold_left
      (fun env (builtin : Rizzo_builtins.builtin_info) ->
        if M.mem builtin.name originals || M.mem builtin.name transformed
           || M.mem builtin.name declarations then env
        else match builtin_binding builtin with
          | Some binding -> M.add builtin.name binding env
          | None -> env)
      M.empty Rizzo_builtins.builtins
  in
  let env =
    M.fold
      (fun name decl env ->
        match unique_find name originals, unique_find name transformed, decl with
        | Some original, Some transformed, Some decl
          when not (Rizzo_builtins.is_builtin name) ->
            (match original_binding original transformed decl with
            | Some binding -> M.add name binding env
            | None -> env)
        | _ -> env)
      declarations builtins
  in
  let functions =
    List.map (fun (name, Fun (params, body)) ->
      let param_facts =
        match M.find_opt name env with
        | Some (Function { parameters; _ }) when List.length params = List.length parameters ->
            parameters
        | _ -> List.map (fun _ -> Unknown) params
      in
      let local_env =
        List.fold_left2 (fun env name fact -> M.add name (Value fact) env) env params param_facts
      in
      name, Fun (params, specialize_body local_env body)) functions
  in
  let globals = List.map (fun (name, body) -> name, specialize_body env body) globals in
  RefProg { functions; globals }
