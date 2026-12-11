open Aoc26

let read_file path = In_channel.with_open_text path In_channel.input_all

let timed f x =
  let t0 = Unix.gettimeofday () in
  let r = f x in
  (r, (Unix.gettimeofday () -. t0) *. 1000.)

let solvers = function
  | 1 -> (Day01.part1, Day01.part2)
  | 2 -> (Day02.part1, Day02.part2)
  | 3 -> (Day03.part1, Day03.part2)
  | 4 -> (Day04.part1, Day04.part2)
  | 5 -> (Day05.part1, Day05.part2)
  | 6 -> (Day06.part1, Day06.part2)
  | 7 -> (Day07.part1, Day07.part2)
  | 8 -> (Day08.part1, Day08.part2)
  | 9 -> (Day09.part1, Day09.part2)
  | 10 -> (Day10.part1, Day10.part2)
  | 11 -> (Day11.part1, Day11.part2)
  | n -> failwith (Printf.sprintf "Day %d not solved yet" n)

let () =
  let day = int_of_string Sys.argv.(1) in
  let input = read_file (Printf.sprintf "inputs/day%02d.txt" day) in
  let part1, part2 = solvers day in
  let r1, ms1 = timed part1 input in
  Printf.printf "Part 1: %s (%.3f ms)\n" r1 ms1;
  let r2, ms2 = timed part2 input in
  Printf.printf "Part 2: %s (%.3f ms)\n" r2 ms2
