open Aoc26

let day11_example =
  {|
acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359
|}

let () =
  assert (Day11.parse_line "acc = acc + 513" = (Add 513, Always));
  assert (Day11.parse_line "acc = 1538 - acc" = (Sub 1538, Always));
  assert (Day11.parse_line "acc = acc + 48 if acc < 460" = (Add 48, Less 460));
  assert (
    Day11.parse_line "acc = 2109 - acc if acc > 1055" = (Sub 2109, Greater 1055));

  assert (Day11.part1 day11_example = "3545");
  assert (Day11.part2 day11_example = "");

  print_endline "Day11 ok"
