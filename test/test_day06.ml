open Aoc26

let day06_example = {|
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
|}

let () =
  assert (Day06.parse_line "7-8" = (7, [ 8 ]));
  assert (Day06.parse_line "5-7,6,2" = (5, [ 7; 6; 2 ]));
  assert (Day06.part1 day06_example = "6");
  assert (Day06.part2 "" = "");

  print_endline "Day06 ok"
