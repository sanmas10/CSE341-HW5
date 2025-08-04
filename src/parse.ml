open Errors

module PST = struct
  type t =
    | Atom of string
    | Node of t list

  let to_string pst =
    let rec loop buf pst =
      match pst with
      | Atom s -> Buffer.add_string buf s
      | Node [] -> Buffer.add_string buf "()"
      | Node (x :: xs) ->
          Buffer.add_char buf '(';
          loop buf x;
          let rec list_loop xs =
            match xs with
            | [] -> ()
            | x :: xs ->
                Buffer.add_char buf ' ';
                loop buf x;
                list_loop xs
          in
          list_loop xs;
          Buffer.add_char buf ')'
    in
    let buf = Buffer.create 16 in
    loop buf pst;
    Buffer.contents buf
end

module PSTParser : sig
  module Tok = Lex.Token

  val parse : Tok.t Stream.t -> PST.t Stream.t
end = struct
  module Tok = Lex.Token

  type state =
    | Start
    | ReadList of PST.t list * state

  let rec loop state tokens =
    match Stream.next tokens with
    | None -> (
        match state with
        | Start -> Stream.empty
        | ReadList (_, _) ->
            failwith "PSTParser: unexpected end of input")
    | Some (tok, toks) -> (
        match (state, tok) with
        | Start, Tok.LParen ->
            let st = ReadList ([], Start) in
            loop st toks
        | Start, Tok.RParen -> failwith "PSTParser: Unexpected ')' "
        | Start, Tok.Sym t ->
            Stream.cons (PST.Atom t) (fun () -> loop Start toks)
        | ReadList (psts, paused), Tok.LParen ->
            (* start reading a new sublist *)
            let st = ReadList ([], ReadList (psts, paused)) in
            loop st toks
        | ReadList (psts, Start), Tok.RParen ->
            (* finished with all sublists *)
            let pst = PST.Node (List.rev psts) in
            Stream.cons pst (fun () -> loop Start toks)
        | ReadList (psts_1, ReadList (psts_2, paused)), Tok.RParen ->
            (* finished a sublist, resume previous paused state *)
            let pst = PST.Node (List.rev psts_1) in
            let st = ReadList (pst :: psts_2, paused) in
            loop st toks
        | ReadList (psts, paused), Tok.Sym t ->
            (* read an atom onto the current list *)
            let st = ReadList (PST.Atom t :: psts, paused) in
            loop st toks)


  let parse (tokens : Tok.t Stream.t) : PST.t Stream.t =
    loop Start tokens
end

module Expr = struct
  module E = Syntax.Expr
  module V = Syntax.Val

  let of_pst pst =
    let rec loop pst =
      match pst with
      | PST.Atom s -> (
          try E.Val (V.Int (int_of_string s)) with
          | Failure _ -> (
              match s with
              | "true" -> E.Val (V.Bool true)
              (* TODO: add cases for other keywords here *)
              | _ -> E.Var s))
      | PST.Node [] ->
          raise
            (AbstractSyntaxError "Expected expression but got '()'")
      | PST.Node (hd :: args) -> (
          match (hd, args) with
          | PST.Node _, _ ->
              raise
                (AbstractSyntaxError
                   ("Expressions must start with a symbol, but got "
                   ^ PST.to_string hd))
          | PST.Atom "+", [ left; right ] ->
              E.Add (loop left, loop right)
          | PST.Atom "+", _ ->
              raise
                (AbstractSyntaxError
                   ("operator + expects 2 args but got "
                   ^ PST.to_string pst))
          | PST.Atom "if", [ prd; thn; els ] ->
              E.If (loop prd, loop thn, loop els)
          | PST.Atom "if", _ ->
              raise
                (AbstractSyntaxError
                   ("'if' expression expects 3 args but got "
                   ^ PST.to_string pst))
          | PST.Atom f, _ ->
              raise (AbstractSyntaxError ("Unknown operator " ^ f)))
    in
    loop pst


  let parse = Stream.map of_pst
end

module Binding = struct
  module Binding = Syntax.Binding

  let of_pst pst =
    match pst with
    | PST.Atom _ -> Binding.Expr (Expr.of_pst pst)
    | PST.Node [] ->
        raise (AbstractSyntaxError "Expected binding but got '()'")
    | PST.Node (hd :: args) -> (
        match (hd, args) with
        | PST.Atom "define", [ PST.Atom var; rhs ] ->
            Binding.Var (var, Expr.of_pst rhs)
        | PST.Atom "define", _ ->
            raise (AbstractSyntaxError "malformed define")
        (* TODO: parse test bindings here *)
        | _ -> Binding.Expr (Expr.of_pst pst))


  let parse = Stream.map of_pst
end
