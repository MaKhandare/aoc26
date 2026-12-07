open Aoc26

let () =
  assert (Day02.part1 "roygbv" = "11");
  assert (Day02.part1 "vbgyor" = "30");
  assert (Day02.part1 "vvvvvv" = "35");

  assert (Day02.part2 "rybryb" = "32");
  assert (Day02.part2 "vrvbvg" = "33");
  assert (Day02.part2 "groovyyoyo" = "55");
  assert (Day02.part2 "roygbvroygbvroygbv" = "103");

  print_endline "Day02 ok"
