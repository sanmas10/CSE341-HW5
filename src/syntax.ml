module Val = struct
  type t =
    | Bool of bool
    | Int of int
    | Nil
    | Cons of t * t

  let rec to_string v =
    match v with
    | Bool b -> string_of_bool b
    | Int i -> string_of_int i
    | Nil -> "nil"
    | Cons (v1, v2) ->
        Printf.sprintf "(%s, %s)" (to_string v1) (to_string v2)
end

module Expr = struct
  type t =
    | Val of Val.t
    | Var of string
    | Add of t * t
    | Sub of t * t
    | Mul of t * t
    | Eq of t * t
    | If of t * t * t
    | Let of string * t * t
    | Cons of t * t
    | IsNil of t
    | IsCons of t
    | Car of t
    | Cdr of t

  let rec to_string e =
    match e with
    | Val v -> Val.to_string v
    | Var x -> Printf.sprintf "Var(%s)" x
    | Add (e1, e2) ->
        Printf.sprintf "Add(%s, %s)" (to_string e1) (to_string e2)
    | Sub (e1, e2) ->
        Printf.sprintf "Sub(%s, %s)" (to_string e1) (to_string e2)
    | Mul (e1, e2) ->
        Printf.sprintf "Mul(%s, %s)" (to_string e1) (to_string e2)
    | Eq (e1, e2) ->
        Printf.sprintf "Eq(%s, %s)" (to_string e1) (to_string e2)
    | If (e1, e2, e3) ->
        Printf.sprintf "If(%s, %s, %s)" (to_string e1) (to_string e2)
          (to_string e3)
    | Let (x, e, b) ->
        Printf.sprintf "Let(%s, %s, %s)" x (to_string e) (to_string b)
    | Cons (e1, e2) ->
        Printf.sprintf "Cons(%s, %s)" (to_string e1) (to_string e2)
    | IsNil e -> Printf.sprintf "IsNil(%s)" (to_string e)
    | IsCons e -> Printf.sprintf "IsCons(%s)" (to_string e)
    | Car e -> Printf.sprintf "Car(%s)" (to_string e)
    | Cdr e -> Printf.sprintf "Cdr(%s)" (to_string e)
end

module Binding = struct
  type t =
    | Var of string * Expr.t
    | Test of Expr.t
    | Expr of Expr.t

  let to_string b =
    match b with
    | Var (s, e) ->
        Printf.sprintf "(define %s %s)" s (Expr.to_string e)
    | Test e -> Printf.sprintf "(test %s)" (Expr.to_string e)
    | Expr e -> Expr.to_string e
end
