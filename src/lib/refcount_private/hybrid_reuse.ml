open Refcount_core
open Collections

type shape = Unknown | Positive | Static_bool

type disposition = Keep | Drop | Null

type group = {
  mutable disposition: disposition;
}

type token_state = Pending | Consumed

let unsupported token reason =
  failwith (Printf.sprintf "hybrid reuse: invalid token '%s': %s" token reason)

let ctor_fields = function
  | Ctor { fields; _ } -> fields
  | Signal { head; tail } -> [head; tail]

let positive_ctor ctor =
  if ctor_fields ctor = [] then Unknown else Positive

(* These saturated runtime builtins return rz_bool_ctor's static objects,
   whose reference counts start at -1. Under the runtime's static lifetime
   invariant, these are never uniquely owned. They are not immediate values.
   Keep their ordinary RC operations, but never attempt to reuse their storage. *)
let static_bool_builtin builtins top_names env name args =
  let arity = match name with
    | "not" -> 1
    | "eq" | "lt" | "leq" | "gt" | "geq" -> 2
    | _ -> 0
  in
  arity > 0 && List.length args = arity
  && not (StringSet.mem name top_names)
  && not (StringMap.mem name env)
  && StringMap.find_opt name builtins = Some (List.init arity (fun _ -> Borrowed))

let run_hybrid_reuse ~builtins (RefProg { functions; globals }) =
  let top_names = StringSet.of_list (List.map fst functions @ List.map fst globals) in
  let globals_env =
    List.fold_left (fun env (name, _) -> StringMap.add name Unknown env) StringMap.empty globals
  in
  let shape env x = Option.value (StringMap.find_opt x env) ~default:Unknown in
  let rhs_shape env = function
    | RCtor ctor | RReuse (_, ctor) -> positive_ctor ctor
    | RCall (name, args) when static_bool_builtin builtins top_names env name args -> Static_bool
    | _ -> Unknown
  in
  (* Check every path in the original counted body before constructing its
     rewritten form. Each reset owns one group. Branches share its disposition
     but track consumption independently. A missing consumer or a token drop
     requires replacing the entire group, not just that branch: a unique
     reset leaves a raw shell whose fields have already been released. *)
  let rec prepare env tokens body =
    let reject_use x =
      if StringMap.mem x tokens then unsupported x "used as an ordinary value"
    in
    let check_primitive = function
      | Var x -> reject_use x
      | Const _ -> ()
    in
    let check_ctor ctor = List.iter check_primitive (ctor_fields ctor) in
    let check_binding x =
      if StringMap.mem x tokens then unsupported x "rebound"
    in
    let consume token =
      match StringMap.find_opt token tokens with
      | Some (group, Pending) -> group, StringMap.add token (group, Consumed) tokens
      | Some (_, Consumed) -> unsupported token "consumed more than once"
      | None -> unsupported token "no enclosing reset"
    in
    let mark_incomplete group =
      if group.disposition = Keep then group.disposition <- Drop
    in
    let prepare_reset env source token disposition rest =
      reject_use source;
      check_binding token;
      let group = { disposition } in
      let env = StringMap.add token Unknown env in
      let rest = prepare env (StringMap.add token (group, Pending) tokens) rest in
      group, rest
    in
    match body with
    | FnRet p ->
        check_primitive p;
        StringMap.iter (fun _ (group, state) ->
          if state = Pending then mark_incomplete group) tokens;
        fun () -> body
    | FnCase (x, arms) ->
        reject_use x;
        let arms = List.map (fun arm ->
          let env =
            match arm.tag, arm.num_fields with
            | Some _, Some n when n > 0 && StringMap.mem x env ->
                StringMap.add x Positive env
            | _ -> env
          in
          arm, prepare env tokens arm.body) arms
        in
        fun () -> FnCase (x, List.map (fun (arm, rest) -> { arm with body = rest () }) arms)
    | FnInc (x, FnLet (token, RReset source, rest))
        when x = source && shape env x = Positive ->
        let _, rest = prepare_reset env source token Null rest in
        fun () -> rest ()
    | FnInc (x, FnLet (y, (RCtor (Ctor { fields = [Var field]; _ }) as rhs),
                      FnLet (token, RReset source, rest)))
        when x = field && x = source && x <> y && shape env x = Positive ->
        reject_use x;
        check_binding y;
        (* The increment supplies the reference the reset consumes. The
           ordinary constructor keeps the other reference alive, so the reset
           cannot return a shell. Transfer the original reference directly. *)
        let _, rest = prepare_reset (StringMap.add y Positive env) source token Null rest in
        fun () -> FnLet (y, rhs, rest ())
    | FnInc (x, rest) ->
        reject_use x;
        let rest = prepare env tokens rest in
        fun () -> FnInc (x, rest ())
    | FnDec (x, rest) ->
        (match StringMap.find_opt x tokens with
         | Some _ ->
             let group, tokens = consume x in
             mark_incomplete group;
             let rest = prepare env tokens rest in
             fun () -> rest ()
         | None ->
             let rest = prepare env tokens rest in
             fun () -> FnDec (x, rest ()))
    | FnLet (token, RReset source, rest) ->
        let disposition = if shape env source = Static_bool then Drop else Keep in
        let group, rest = prepare_reset env source token disposition rest in
        fun () ->
          (match group.disposition with
           | Keep -> FnLet (token, RReset source, rest ())
           | Drop -> FnDec (source, rest ())
           | Null -> assert false)
    | FnLet (x, RReuse (token, ctor), rest) ->
        check_binding x;
        check_ctor ctor;
        let group, tokens = consume token in
        let rest = prepare (StringMap.add x (positive_ctor ctor) env) tokens rest in
        fun () ->
          let rhs = match group.disposition with
            | Keep -> RReuse (token, ctor)
            | Drop | Null -> RCtor ctor
          in
          FnLet (x, rhs, rest ())
    | FnLet (x, rhs, rest) ->
        check_binding x;
        (match rhs with
         | RConst _ -> ()
         | RCall (name, args) | RPartialApp (name, args) ->
             reject_use name; List.iter check_primitive args
         | RVarApp (name, arg) -> reject_use name; check_primitive arg
         | RCtor ctor -> check_ctor ctor
         | RProj (_, name) -> reject_use name
         | RReset _ | RReuse _ -> assert false);
        let rest = prepare (StringMap.add x (rhs_shape env rhs) env) tokens rest in
        fun () -> FnLet (x, rhs, rest ())
  in
  let functions = List.map (fun (name, Fun (params, body)) ->
    let env = List.fold_left (fun env p -> StringMap.add p Unknown env) globals_env params in
    name, Fun (params, prepare env StringMap.empty body ())) functions in
  let globals = List.map (fun (name, body) ->
    name, prepare globals_env StringMap.empty body ()) globals in
  RefProg { functions; globals }
