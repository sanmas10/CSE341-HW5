open Trefoil2lib
open Errors
module B = Syntax.Binding
module E = Syntax.Expr
module V = Syntax.Val

let%test _ = Run.expr_of_string "3" = E.Val (V.Int 3)

let%test _ = Run.expr_of_string "-10" = E.Val (V.Int (-10))

let%test "parsing_false" =
  Run.expr_of_string "false" = E.Val (V.Bool false)


let%test "test_add_abstract_syntax_error" =
  try
    ignore (Run.expr_of_string "(+ 1)");
    false
  with
  | AbstractSyntaxError _ -> true


(* Here is a template for a psrsing test for let expressions *)
let%test _ =
  let parsed_let = Run.expr_of_string "(let ((x 3)) (+ x 1))" in
  (* TODO: replace "E.Val V.Nil" on the next line with the correct AST for the
     expression above by calling your Let constructor. *)
  let manually_constructed_let = E.Val V.Nil in
  parsed_let = manually_constructed_let


(* TODO: test parsing malformed let expressions by filling in the template.*)
let%test _ =
  try
    ignore (Run.expr_of_string "TODO: your expression here");
    false
  with
  | AbstractSyntaxError _ -> true


let%test "test binding parsing" =
  let parsed_test =
    Run.binding_of_string "TODO: your test binding string here"
  in
  (* TODO: replace the right hand side of the equals sign on the next line with
      the correct AST for your test binding above by calling your constructor. *)
  let manually_constructed_test = B.Var ("replace", E.Var "me") in
  parsed_test = manually_constructed_test


let%test "test binding parsing malformed" =
  try
    ignore (Run.binding_of_string "(test 1 2)");
    false
  with
  | AbstractSyntaxError _ -> true
