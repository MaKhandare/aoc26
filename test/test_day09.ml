open Aoc26

let day09_example = {|
...#..
......
F...F.
L..7..
......
...#..
|}

let day09_example_2 = {|
F-7
|#|
L-J
|}

let day09_example_3 =
  {|
..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........
|}

let () =
  let open Day09 in
  assert (dirs 'F' = [ Down; Right ]);
  assert (dirs '.' = []);
  assert (dirs '#' = []);
  assert (step (3, 5) Up = (2, 5));
  assert (step (3, 5) Right = (3, 6));
  assert (opposite Left = Right);

  let g = parse day09_example in
  assert (get g (0, 0) = '.');
  assert (get g (2, 0) = 'F');
  assert (get g (0, 3) = '#');
  assert (get g (-1, 0) = '#');

  assert (link g (0, 0) Up = No);
  assert (link g (0, 0) Right = Unknown);
  assert (link g (2, 1) Left = Yes);
  assert (link g (1, 0) Down = No);

  assert (fits g (0, 0) 'F');
  assert (candidates g (0, 0) = [ 'F' ]);
  assert (candidates g (0, 2) = [ '7' ]);
  assert (candidates g (0, 1) = [ '-'; 'F'; '7' ]);

  assert (Seq.length (damaged g) = 30);
  assert (Seq.length (damaged (parse day09_example_2)) = 0);

  assert (try_fill g (0, 0));
  assert (get g (0, 0) = 'F');
  assert (not (try_fill g (0, 1)));
  assert (get g (0, 1) = '.');

  assert (Day09.part1 day09_example = "290521");
  assert (Day09.part1 day09_example_2 = "50104");
  assert (Day09.part1 day09_example_3 = "1853455");

  assert (Day09.part2 day09_example = "662985");
  assert (Day09.part2 day09_example_3 = "2663193");

  print_endline "Day09 ok"
