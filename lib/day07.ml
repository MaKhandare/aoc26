(*
    idea:
    - parse everything into a hashtbl first (name -> instruction)
    - variant type again like day05: At, From, Between
    - one recursive function that looks up the instruction:
      - is at -> done return the pos
      - from X -> resolve X, add offset
      - between X and Y -> resolve X and Y, then ((x1 + x2) / 2, (y1 + y2) / 2)

    Part1 (~0.21ms):
    okay. that was comfortable. nice and easy.

    Part2: huh?????

    manual check:
    X is between PSDP and TKQPJF
    PSDP is ??
    TKQPJF is -166,+60 from FTDTQ
    FTDTQ is ??

    PSDP and FTDTQ are not defined at all.. oh no

*)

type location =
  | At of int * int
  | From of int * int * string
  | Between of string * string

let coords s =
  match String.split_on_char ',' s with
  | [ x; y ] -> (int_of_string x, int_of_string y)
  | _ -> failwith ("coords wrong" ^ s)

let parse_line line =
  match String.split_on_char ' ' line with
  | [ name; "is"; "at"; xy ] ->
      let x, y = coords xy in
      (name, At (x, y))
  | [ name; "is"; dxy; "from"; other ] ->
      let dx, dy = coords dxy in
      (name, From (dx, dy, other))
  | [ name; "is"; "between"; a; "and"; b ] -> (name, Between (a, b))
  | _ -> failwith ("messed up: " ^ line)

let rec resolve table name =
  match Hashtbl.find table name with
  | At (x, y) -> (x, y)
  | From (dx, dy, other) ->
      let x, y = resolve table other in
      (x + dx, y + dy)
  | Between (a, b) ->
      let x1, y1 = resolve table a in
      let x2, y2 = resolve table b in
      ((x1 + x2) / 2, (y1 + y2) / 2)

let parse input =
  Util.lines input |> List.map parse_line |> List.to_seq |> Hashtbl.of_seq

let part1 input =
  parse input |> fun table ->
  resolve table "SHOVEL" |> fun (x, y) -> Printf.sprintf "%d,%d" x y

let part2 input = ""
