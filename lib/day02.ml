(*
   playing around with rec functions.
   it's melting my brain lol
*)

let track = "roygbv"
let color_at p = track.[p mod 6]

let walk_to pos c =
  let rec go p =
    let p = p + 1 in
    if color_at p = c then p else go p
  in
  go pos

let part1 input =
  Util.lines input |> String.concat "" |> String.fold_left walk_to 0

let part2 input =
  let counts = Array.make 6 0 in

  Util.lines input |> String.concat ""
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
  go 0 total
