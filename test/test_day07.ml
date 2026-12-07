open Aoc26

let day07_example =
  {|
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
|}

let () =
  assert (Day07.parse_line "A is at 10606,13707" = ("A", At (10606, 13707)));
  assert (Day07.parse_line "B is +17,-161 from A" = ("B", From (17, -161, "A")));
  assert (Day07.parse_line "D is between E and B" = ("D", Between ("E", "B")));

  assert (Day07.part1 day07_example = "10185,13797");

  print_endline "Day07 ok"
