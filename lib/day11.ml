(*
    part1(~0.05ms):
        too easy. just parse lines. this means part2 will be a nightmare lol
*)

type op = Add of int | Sub of int
type cond = Always | Less of int | Greater of int

let condition line = function
  | [] -> Always
  | [ "if"; _; "<"; v ] -> Less (int_of_string v)
  | [ "if"; _; ">"; v ] -> Greater (int_of_string v)
  | _ -> failwith ("messed up parsing condition " ^ line)

let value line =
  match String.split_on_char ' ' line with
  | _ :: _ :: "acc" :: "+" :: v :: rest ->
      (Add (int_of_string v), condition line rest)
  | _ :: _ :: v :: "-" :: "acc" :: rest ->
      (Sub (int_of_string v), condition line rest)
  | _ -> failwith ("messed up parsing line " ^ line)

let part1 input =
  Util.lines input |> List.map value
  |> List.fold_left
       (fun acc (op, cond) ->
         match cond with
         | Less v ->
             if acc < v then match op with Add v -> acc + v | Sub v -> v - acc
             else acc
         | Greater v ->
             if acc > v then match op with Add v -> acc + v | Sub v -> v - acc
             else acc
         | Always -> ( match op with Add v -> acc + v | Sub v -> v - acc))
       2026
  |> string_of_int

let part2 input = ""
