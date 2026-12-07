open Aoc26

let day01_example =
  {|
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
|}

let () =
  assert (Day01.part1 day01_example = "186276");
  assert (Day01.part2 day01_example = "193050");
  print_endline "Day01 ok"
