open Ast
open Refcount

module M = Collections.StringMap
module S = Collections.StringSet

let arithmetic_operator = function
  | "add" -> Some "+"
  | "sub" -> Some "-"
  | "mul" -> Some "*"
  | _ -> None

let select ~typed ~lowered ~transformed (RefProg { functions; globals }) =
  let open Perceus_immediate in
  let originals = original_declarations ~typed ~lowered in
  let transformed = by_name (top_lets transformed) in
  let declarations =
    unique_map
      (List.map (fun (name, Fun (params, _)) -> name, Rc_function params) functions
       @ List.map (fun (name, _) -> name, Rc_global) globals)
  in
  (* Reuse the original declaration identity check, but inspect the exact
     types, since Immediate also describes values other than Int. *)
  let candidates =
    M.filter_map
      (fun name decl ->
        match unique_find name originals, unique_find name transformed, decl with
        | Some ((typed_rhs, _, _) as original), Some transformed, Some (Rc_function params as decl)
          when not (Rizzo_builtins.is_builtin name) ->
            (match original_binding original transformed decl, strip_annotation typed_rhs with
            | Some (Function _), EFun (typed_params, body, _)
              when List.for_all
                     (fun p -> ann_get_type (pattern_get_ann p) = TInt)
                     typed_params
                   && ann_get_type (expr_get_ann body) = TInt ->
                Some (List.length params)
            | _ -> None)
        | _ -> None)
      declarations
  in
  let builtin_arithmetic name =
    Option.is_some (arithmetic_operator name)
    && not (M.mem name originals || M.mem name transformed || M.mem name declarations)
    && Rizzo_builtins.is_builtin name
  in
  (* The boxed backend treats function names as closure references even in
     primitive operands. Never mistake such a name for a raw local. *)
  let local_name name =
    not (Rizzo_builtins.is_builtin name || M.mem name declarations)
  in
  let integer locals = function
    | Const (CInt _) -> true
    | Var name -> S.mem name locals
    | _ -> false
  in
  let rec integer_body selected locals = function
    | FnRet p -> integer locals p
    | FnInc (name, rest) | FnDec (name, rest) ->
        S.mem name locals && integer_body selected locals rest
    | FnLet (name, rhs, rest) ->
        local_name name && not (S.mem name locals)
        && (match rhs with
            | RConst (CInt _) -> true
            | RCall (callee, args) ->
                List.for_all (integer locals) args
                && (if builtin_arithmetic callee then List.length args = 2
                    else S.mem callee selected
                         && M.find_opt callee candidates = Some (List.length args))
            | _ -> false)
        && integer_body selected (S.add name locals) rest
    | FnCase _ -> false
  in
  (* A function can only join once every callee has joined. Starting with
     the empty set excludes recursion, including mutually recursive cycles. *)
  let rec fixed_point selected =
    let next =
      List.fold_left (fun acc (name, Fun (params, body)) ->
        if M.mem name candidates && List.for_all local_name params
           && integer_body selected (S.of_list params) body
        then S.add name acc
        else acc)
        selected functions
    in
    if S.equal selected next then selected else fixed_point next
  in
  fixed_point S.empty
