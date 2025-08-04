open Errors

module Expr = struct
  module V = Syntax.Val
  module E = Syntax.Expr

  let expect_int v =
    match v with
    | V.Int i -> i
    | _ -> raise (RuntimeError ("Expected int, got " ^ V.to_string v))


  let expect_bool v =
    match v with
    | V.Bool b -> b
    | _ ->
        raise (RuntimeError ("Expected bool, got " ^ V.to_string v))


  let rec interp_with_env env e =
    match e with
    | E.Val v -> v
    | E.Var v -> (
        match Env.lkup v env with
        | None -> raise (RuntimeError ("Unbound var " ^ v))
        | Some v -> v)
    | E.Add (e1, e2) ->
        let v1 = interp_with_env env e1 in
        let v2 = interp_with_env env e2 in
        V.Int (expect_int v1 + expect_int v2)
    (* TODO: implement other cases here *)
    | _ -> failwith "not yet implemented"


  let interpret (e : E.t) : V.t = interp_with_env Env.empty e
end

module Binding = struct
  module B = Syntax.Binding
  module V = Syntax.Val

  let interpret env binding =
    match binding with
    | B.Var (x, e) ->
        let v = Expr.interp_with_env env e in
        Printf.printf "%s = %s\n" x (V.to_string v);
        Env.bind x v env
    | B.Expr e ->
        let v = Expr.interp_with_env env e in
        print_endline (V.to_string v);
        env
    (* TODO: implement test bindings here *)
    | _ -> failwith "not implemented"


  let interpret_bindings = List.fold_left interpret
end
