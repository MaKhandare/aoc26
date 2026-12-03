(*
   part1:

   for every row, get cols that have tree,
   pair every tree with trees on the right,
   distance = right tree - left tree,
   its a square if going distance down from both trees is a #


   part2:
   TODO:
   hmmm. so part 1 obviously only works with axis aligned squares. i guess ill
   have to make a pair with EVERY tree combination and check them all?
   will try in the evening

*)

let tree_cols row =
  List.init (String.length row) Fun.id |> List.filter (fun c -> row.[c] = '#')

let rec pairs = function
  | [] -> []
  | x :: rest -> List.map (fun y -> (x, y)) rest @ pairs rest

let is_tree grid row col = row < Array.length grid && grid.(row).[col] = '#'

let part1 input =
  let grid = Util.lines input |> Array.of_list in

  grid
  |> Array.mapi (fun r row ->
      pairs (tree_cols row)
      |> List.filter (fun (c1, c2) ->
          let d = c2 - c1 in
          is_tree grid (r + d) c1 && is_tree grid (r + d) c2)
      |> List.length)
  |> Array.fold_left ( + ) 0

let part2 input = 0
