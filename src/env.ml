module StrMap = Map.Make (String)

type value = Syntax.Val.t

type t = value StrMap.t

let empty : t = StrMap.empty

let bind : string -> value -> t -> t = StrMap.add

let lkup : string -> t -> value option = StrMap.find_opt

let to_string (value_to_string : value -> string) (map : t) : string =
  let bindings = StrMap.bindings map in
  let binding_strings =
    List.map
      (fun (k, v) -> Printf.sprintf "%s: %s" k (value_to_string v))
      bindings
  in
  "{ " ^ String.concat "; " binding_strings ^ " }"
