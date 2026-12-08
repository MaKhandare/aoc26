(*

    part1 (~0.009ms):
      save params into ocaml record.
      generate string until start + length - 1 is reached
      take substring from start -1 to length

    part2:
      well. just adding 100_000_000_000_000 to the start and hoping for the
      best did not work. a string 100 trillion letters long is a bit too much
      lol

      need to find each letter without building the complete string somehow

*)

type params = { seed : string; start : int; length : int }

let value line =
  match String.split_on_char ':' line with
  | [ _; v ] -> String.trim v
  | _ -> failwith ("messed up: " ^ line)

let parse input =
  match Util.lines input |> List.map value with
  | [ seed; start; length ] ->
      { seed; start = int_of_string start; length = int_of_string length }
  | _ -> failwith "expected 3 lines"

let step s n =
  let reversed = String.init n (fun i -> s.[(2 * n) - 2 - i]) in
  s ^ reversed

let rec grow s n target =
  if String.length s >= target then s else grow (step s n) (n + 1) target

let part1 input =
  parse input |> fun p ->
  grow p.seed 1 (p.start + p.length - 1) |> fun s ->
  String.sub s (p.start - 1) p.length

let part2 input = ""
