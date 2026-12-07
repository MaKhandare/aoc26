open Aoc26

let day05_example = {|
[9] [*9] [/2] [1->9] [oct] [bksp]
|}

let () =
  assert (Day05.press (Append 3) 0 = 3);
  assert (Day05.press (Append 3) 3 = 33);
  assert (Day05.press (Mul 11) 0 = 0);
  assert (Day05.press (Mul 11) 123 = 1353);
  assert (Day05.press (Div 7) 118 = 16);
  assert (Day05.press (Div 7) 16 = 2);
  assert (Day05.press (Replace ('1', '8')) 101 = 808);
  assert (Day05.press (Replace ('0', '8')) 0 = 8);
  assert (Day05.press Oct 123 = 173);
  assert (Day05.press Oct 173 = 255);
  assert (Day05.press Bksp 26 = 2);
  assert (Day05.press Bksp 2 = 0);
  assert (Day05.press Bksp 0 = 0);

  assert (Day05.part1 day05_example = "4268");
  assert (Day05.part2 day05_example = "35332647");

  print_endline "Day05 ok"
