(*
   part1 (~0.3ms):

   for every row, get cols that have tree,
   pair every tree with trees on the right,
   distance = right tree - left tree,
   its a square if going distance down from both trees is a #


   part2 (~70ms):

   part 1 obviously only works with axis aligned squares, so make a pair with
   EVERY tree combination. each pair is a possible side of a square.

   example: A -> B is right and down, B -> C is down and left,
   C -> D is left and up, D -> A is up and right.
   swap the numbers of the step and negate one,
   (dr, dc) -> (dc, -dr)

   the square can be on both sides of the pair, so i had to check both turns:
   (dc, -dr) and (-dc, dr)

   every square has 4 sides so it gets counted 4 times -> divide by 4

   time complexity wise, this is O(T**2) where T is number of trees, so O(n**4)
   if every cell is a tree :(

   i think building up the pairs is also very expensive with the real input. i
   wonder how much of that 70ms is for the allocation alone. quick check told
   me, it has over 860k pairs. maybe this big allocation can be prevented
   somehow?

   also since i am dividing by 4 at the end, i am probably doing 4x the work i
   guess?

   i want to find a better way for this.. will investigate

   UPDATE (~6ms):

   most of the 70ms was the allocation! counting while going through the trees
   instead of building the 860k pairs first already makes it way faster.

   also got rid of the 4x work: trees are in reading order, so every pair goes
   from top to bottom. a square has two side directions and only one of them
   goes down and right (or straight down): dr > 0 && dc >= 0. that direction is
   on two opposite sides, and the turn (dc, -dr) only finds the square from one
   of them -> every square counts once, no divide by 4

   and since the trees are sorted by row, dr only grows. the corner at c1 - dr
   needs dr <= c1, so once thats false i can stop looking

   still O(T**2) though, but i think thats fine. if every cell is a tree there
   are ~T**2 squares anyway, so you cant really do better than that i think

*)

let tree_cols row =
  List.init (String.length row) Fun.id |> List.filter (fun c -> row.[c] = '#')

let rec pairs = function
  | [] -> []
  | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest

let is_tree grid row col =
  row >= 0
  && row < Array.length grid
  && col >= 0
  && col < String.length grid.(row)
  && grid.(row).[col] = '#'

let trees grid =
  grid |> Array.to_list
  |> List.mapi (fun r row -> tree_cols row |> List.map (fun c -> (r, c)))
  |> List.concat

let part1 input =
  let grid = Util.lines input |> Array.of_list in

  grid
  |> Array.mapi (fun r row ->
      pairs (tree_cols row)
      |> List.filter (fun (c1, c2) ->
          let d = c2 - c1 in
          is_tree grid (r + d) c1 && is_tree grid (r + d) c2)
      |> List.length)
  |> Array.fold_left ( + ) 0 |> string_of_int

(*
let part2 input =
  let grid = Util.lines input |> Array.of_list in

  let is_square ((r1, c1), (r2, c2)) (dr, dc) =
    is_tree grid (r1 + dr) (c1 + dc) && is_tree grid (r2 + dr) (c2 + dc)
  in

  let squares ((r1, c1), (r2, c2)) =
    let dr = r2 - r1 and dc = c2 - c1 in
    [ (-dc, dr); (dc, -dr) ]
    |> List.filter (is_square ((r1, c1), (r2, c2)))
    |> List.length
  in

  let total =
    pairs (trees grid) |> List.map squares |> List.fold_left ( + ) 0
  in
  total / 4
*)

let part2 input =
  let grid = Util.lines input |> Array.of_list in

  (* only accept down and right (or down only) so every square counts once *)
  let is_square (r1, c1) (r2, c2) =
    let dr = r2 - r1 and dc = c2 - c1 in
    dr > 0 && dc >= 0
    && is_tree grid (r1 + dc) (c1 - dr)
    && is_tree grid (r2 + dc) (c2 - dr)
  in

  let rec count acc = function
    | [] -> acc
    | ((r1, c1) as a) :: rest ->
        let found =
          List.to_seq rest
          (* corner (r1 + dc, c1 - dr) needs dr <= c1. rows only grow, so
             once dr > c1 it stays that way *)
          |> Seq.take_while (fun (r2, _) -> r2 - r1 <= c1)
          |> Seq.filter (is_square a)
          |> Seq.length
        in
        count (acc + found) rest
  in
  string_of_int (count 0 (trees grid))
