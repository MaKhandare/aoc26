(*
   playing around with rec functions. it's melting my brain lol

   part 2 has mutability just like day01. i am starting to wonder if i am
   valueing immutability too high

   i think its fine if its inside a function. counts is created in part2, used
   there and thrown away, so nobody outside can see it change. part2 is still
   kinda pure: same input, same output?

   an immutable version would work too though: count into a Map, remove a color
   when it is 0 and stop when the map is empty (map operations always return a
   new map)
*)

let track = "roygbv"
let color_at p = track.[p mod 6]

let walk_to pos c =
  let rec go p =
    let p = p + 1 in
    if color_at p = c then p else go p
  in
  go pos

let part1 input = String.trim input |> String.fold_left walk_to 0 |> string_of_int

let part2 input =
  let counts = Array.make 6 0 in

  String.trim input
  |> String.iter (fun c ->
      let i = String.index track c in
      counts.(i) <- counts.(i) + 1);

  let total = Array.fold_left ( + ) 0 counts in

  let rec next pos d =
    let i = (pos + d) mod 6 in
    if counts.(i) > 0 then (
      counts.(i) <- counts.(i) - 1;
      pos + d)
    else next pos (d - 1)
  in

  let rec go pos n = if n = 0 then pos else go (next pos 6) (n - 1) in
  string_of_int (go 0 total)
