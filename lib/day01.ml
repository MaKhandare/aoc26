(*
    this should be O(n) now:

    split lines: n * O(1) = O(n)
    count: n lookups/updates * O(1) = O(n)
    top 3: k entries * O(1) = O(k)
    multiply: 3 items = O(1)

    total: O(n + k) = O(n) because k <= n
*)

let part1 input =
  let counts = Hashtbl.create 2048 in
  Util.lines input
  |> List.iter (fun line ->
      let n = int_of_string line in
      let count = Option.value (Hashtbl.find_opt counts n) ~default:0 in
      Hashtbl.replace counts n (count + 1));
  Hashtbl.fold
    (fun n count top ->
      List.merge (fun (_, a) (_, b) -> Int.compare b a) [ (n, count) ] top
      |> List.take 3)
    counts []
  |> List.fold_left (fun acc (n, _) -> acc * n) 1

let part2 input =
  let counts = Hashtbl.create 2048 in
  Util.lines input
  |> List.iter (fun line ->
      let n = int_of_string line in
      let count = Option.value (Hashtbl.find_opt counts n) ~default:0 in
      Hashtbl.replace counts n (count + 1));
  Hashtbl.fold
    (fun n count top ->
      List.merge (fun (_, a) (_, b) -> Int.compare a b) [ (n, count) ] top
      |> List.take 3)
    counts []
  |> List.fold_left (fun acc (n, _) -> acc * n) 1
