open Aoc26

let day03_example_1 = {|
#...#
.....
.....
.....
#...#
|}

let day03_example_2 = {|
#####
#####
#####
#####
#####
|}

let day03_example_3 = {|
#.#.#
.....
#.#.#
.....
#.#.#
|}

let () =
  assert (Day03.part1 day03_example_1 = 1);
  assert (Day03.part1 day03_example_2 = 30);
  assert (Day03.part1 day03_example_3 = 5);

  assert (Day03.part2 "" = 0);

  print_endline "Day03 ok"
