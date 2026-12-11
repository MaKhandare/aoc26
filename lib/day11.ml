(*
    part1(~0.05ms):
        too easy. just parse lines. this means part2 will be a nightmare lol

    part2:
        well. brute forcing it does not work. was expecting that. worked in
        test input but the real input has very big numbers which increases the
        range by A LOT

        can i somehow start from 2026 and go backwards?
        no idea
*)

type op = Add of int | Sub of int
type cond = Always | Less of int | Greater of int

let condition = function
  | [] -> Always
  | [ "if"; _; "<"; v ] -> Less (int_of_string v)
  | [ "if"; _; ">"; v ] -> Greater (int_of_string v)
  | _ -> failwith "parsing condition error"

let parse_line line =
  match String.split_on_char ' ' line with
  | _ :: _ :: "acc" :: "+" :: v :: rest ->
      (Add (int_of_string v), condition rest)
  | _ :: _ :: v :: "-" :: "acc" :: rest ->
      (Sub (int_of_string v), condition rest)
  | _ -> failwith ("parsing line error: " ^ line)

let apply_instruction acc (op, cond) =
  let should_run =
    match cond with Always -> true | Less v -> acc < v | Greater v -> acc > v
  in
  if not should_run then acc
  else match op with Add v -> acc + v | Sub v -> v - acc

let part1 input =
  Util.lines input |> List.map parse_line
  |> List.fold_left apply_instruction 2026
  |> string_of_int

let part2 input = ""
