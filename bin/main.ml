open Aoc26

let read_file path = In_channel.with_open_text path In_channel.input_all

let solvers = function
  | 1 -> (Day01.part1, Day01.part2)
  | 2 -> (Day02.part1, Day02.part2)
  | n -> failwith (Printf.sprintf "Day %d not solved yet" n)

let () =
  let day = int_of_string Sys.argv.(1) in
  let input = read_file (Printf.sprintf "inputs/day%02d.txt" day) in
  let part1, part2 = solvers day in
  Printf.printf "Part 1: %d\n" (part1 input);
  Printf.printf "Part 2: %d\n" (part2 input)
