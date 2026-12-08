open Aoc26

let day08_example = {|
Seed: abcde
Password start: 60
Password length: 8
|}

let () =
  assert (
    Day08.parse day08_example = Day08.{ seed = "abcde"; start = 60; length = 8 });
  assert (Day08.part1 day08_example = "dceacbed");
  assert (Day08.part2 day08_example = "");

  print_endline "Day08 ok"
