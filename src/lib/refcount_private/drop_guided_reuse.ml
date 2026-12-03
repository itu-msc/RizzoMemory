open Refcount_core
open Collections

(* Based on Tobias's implementation at 4ae9a206 and Lorenzen and Leijen,
   "Reference Counting with Frame Limited Reuse", ICFP 2022.
   Rizzo's signals have five logical fields, six physical fields in debug
   builds. The runtime releases the old payload at reset and rz_reuse_signal
   frees an undersized ordinary five-field shell in debug builds. *)
let ctor_size = function
  | Ctor { fields; _ } -> List.length fields
  | Signal _ -> 5

let positive_size n = if n > 0 then Some n else None

(* An environment entry denotes a local binding, even if its size is unknown.
   A tagged match can refine a local but must not introduce a global. *)
let shape env x = Option.join (StringMap.find_opt x env)

let initial_env params =
  List.fold_left (fun env p -> StringMap.add p None env) StringMap.empty params

let arm_env env x arm =
  match arm.tag, arm.num_fields with
  | Some _, Some n when StringMap.mem x env ->
      StringMap.add x (positive_size n) env
  | _ -> env

let rhs_shape returns = function
  | RCtor ctor -> positive_size (ctor_size ctor)
  | RCall (name, args) ->
      (match StringMap.find_opt name returns with
       | Some (arity, size) when arity = List.length args -> size
       | _ -> None)
  | RConst _ | RPartialApp _ | RVarApp _ | RProj _ | RReset _ | RReuse _ -> None

(* Summarize only direct generated callees whose every returning path has
   the same proven positive size. Unknown external, recursive and indirect
   results cannot establish a size. Repeated scans propagate proven shapes
   through chains of direct calls without assuming a recursive result. *)
let rec return_shape returns env = function
  | FnRet (Var x) -> shape env x
  | FnRet (Const _) -> None
  | FnLet (x, rhs, rest) ->
      return_shape returns (StringMap.add x (rhs_shape returns rhs) env) rest
  | FnInc (_, rest) -> return_shape returns env rest
  | FnDec (x, rest) -> return_shape returns (StringMap.remove x env) rest
  | FnCase (x, first :: rest) ->
      let arm_shape arm = return_shape returns (arm_env env x arm) arm.body in
      (match arm_shape first with
       | Some _ as size when List.for_all (fun arm -> arm_shape arm = size) rest -> size
       | _ -> None)
  | FnCase (_, []) -> None

let infer_return_shapes functions =
  let rec scan returns =
    let next =
      List.fold_left
        (fun acc (name, Fun (params, body)) ->
          if StringMap.mem name acc then acc
          else
            match return_shape acc (initial_env params) body with
            | Some _ as size -> StringMap.add name (List.length params, size) acc
            | None -> acc)
        returns functions
    in
    if StringMap.cardinal next = StringMap.cardinal returns then next
    else scan next
  in
  scan StringMap.empty

(* The name generator does not know which names the source program used.
   Include both binders and references, without filtering out global names. *)
let add_primitive names = function
  | Var x -> StringSet.add x names
  | Const _ -> names

let add_ctor names = function
  | Ctor { fields; _ } -> List.fold_left add_primitive names fields
  | Signal { head; tail } -> add_primitive (add_primitive names head) tail

let add_rhs names = function
  | RConst _ -> names
  | RCall (f, args) | RPartialApp (f, args) ->
      List.fold_left add_primitive (StringSet.add f names) args
  | RVarApp (f, arg) -> add_primitive (StringSet.add f names) arg
  | RCtor ctor -> add_ctor names ctor
  | RProj (_, x) | RReset x -> StringSet.add x names
  | RReuse (x, ctor) -> add_ctor (StringSet.add x names) ctor

let rec add_body names = function
  | FnRet p -> add_primitive names p
  | FnLet (x, rhs, rest) -> add_body (add_rhs (StringSet.add x names) rhs) rest
  | FnCase (x, arms) ->
      List.fold_left (fun names arm -> add_body names arm.body) (StringSet.add x names) arms
  | FnInc (x, rest) | FnDec (x, rest) -> add_body (StringSet.add x names) rest

let run_drop_guided_reuse (RefProg { functions; globals }) =
  let returns = infer_return_shapes functions in
  let global_names = StringSet.of_list (List.map fst globals) in
  let used_names = ref (
    List.fold_left
      (fun names (name, Fun (params, body)) ->
        add_body (List.fold_left (fun names p -> StringSet.add p names)
          (StringSet.add name names) params) body)
      (List.fold_left (fun names (_, body) -> add_body names body) global_names globals)
      functions) in
  let rec fresh_token () =
    let name = Utilities.new_var () in
    if StringSet.mem name !used_names then fresh_token ()
    else (
      used_names := StringSet.add name !used_names;
      name)
  in
  let bind env x rhs = StringMap.add x (rhs_shape returns rhs) env in
  let rec rewrite env tokens = function
    | FnRet _ as body -> body
    | FnCase (x, arms) ->
        FnCase (x, List.map (fun arm -> { arm with body = rewrite (arm_env env x arm) tokens arm.body }) arms)
    | FnLet (x, rhs, rest) ->
        let tokens =
          match rhs with
          | RReset _ -> StringSet.add x tokens
          | RReuse (token, _) -> StringSet.remove token tokens
          | _ -> tokens
        in
        FnLet (x, rhs, rewrite (bind env x rhs) tokens rest)
    | FnInc (x, rest) -> FnInc (x, rewrite env tokens rest)
    | FnDec (x, rest) ->
        let keep_drop () = FnDec (x, rewrite (StringMap.remove x env) tokens rest) in
        match shape env x with
        | Some size when StringSet.is_empty tokens
                         && not (StringSet.mem x global_names)
                         && not (StringSet.mem x (Refcount_analysis.free_vars rest)) ->
            (match find_reuse (StringMap.remove x env) size rest with
             | Some consume ->
                 let token = fresh_token () in
                 FnLet (token, RReset x, consume token)
             | None -> keep_drop ())
        | _ -> keep_drop ()
  (* Search for the first same-size allocation before a branch, return or
     existing reset/reuse. While a token is live, preserve every intervening
     instruction, including drops and calls. A call does not receive the
     token; it holds at most one raw shell in this frame. Reset at the original
     drop releases the fields and unlinks a signal immediately. Resume normal
     rewriting only after the constructor consumes the token. *)
  and find_reuse env size = function
    | FnRet _ | FnCase _ | FnLet (_, (RReset _ | RReuse _), _) -> None
    | FnLet (x, RCtor ctor, rest) when ctor_size ctor = size ->
        Some (fun token ->
          FnLet (x, RReuse (token, ctor),
            rewrite (bind env x (RCtor ctor)) StringSet.empty rest))
    | FnLet (x, rhs, rest) ->
        Option.map (fun consume token -> FnLet (x, rhs, consume token))
          (find_reuse (bind env x rhs) size rest)
    | FnInc (x, rest) ->
        Option.map (fun consume token -> FnInc (x, consume token))
          (find_reuse env size rest)
    | FnDec (x, rest) ->
        Option.map (fun consume token -> FnDec (x, consume token))
          (find_reuse (StringMap.remove x env) size rest)
  in
  RefProg {
    functions = List.map (fun (name, Fun (params, body)) ->
      name, Fun (params, rewrite (initial_env params) StringSet.empty body)) functions;
    globals = List.map (fun (name, body) ->
      name, rewrite StringMap.empty StringSet.empty body) globals;
  }
