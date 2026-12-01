module IntMap = Map.Make (Int)

(* TODO: time complexity of O(n log n) because of sorting. can this be better? *)

let part1 input =
  Util.lines input |> List.map int_of_string
  |> List.fold_left
       (fun counts n ->
         IntMap.update n (fun c -> Some (1 + Option.value c ~default:0)) counts)
       IntMap.empty
  |> IntMap.bindings
  |> List.sort (fun (_, a) (_, b) -> Int.compare b a)
  |> List.take 3
  |> List.fold_left (fun acc (n, _) -> acc * n) 1

(* just turn around the compare function lol *)
let part2 input =
  Util.lines input |> List.map int_of_string
  |> List.fold_left
       (fun counts n ->
         IntMap.update n (fun c -> Some (1 + Option.value c ~default:0)) counts)
       IntMap.empty
  |> IntMap.bindings
  |> List.sort (fun (_, a) (_, b) -> Int.compare a b)
  |> List.take 3
  |> List.fold_left (fun acc (n, _) -> acc * n) 1
