(*
    part1 (~34ms):

    for every damaged tile, check which of the 6 shapes still fit. a shape does
    not fit if:
    - it points at the edge, a # or a trace that does not point back
    - it does not point at a trace that points at it

    if only one shape is left i know what it has to be -> set it. that new
    trace can unlock its neighbours, so go over the whole grid again until a
    pass changes nothing

    a lot of helper functions for this day. kinda like it, kinda not. each func
    is small and easy to test but i feel like i have to jump around a lot more

    part2:

    need to fill the remaining . with proper traces so its one single closed
    loop
    i think i can reuse the deduce func from part1 to get the forced traces.
    and then? some sort of backtracking?
    maybe try filling one '.' with a shape, run deduce and see what happens. if
    there is a '.' left without candidates, the guess cant work.
    if that guess doesnt break, take the next . and try the shapes. it that
    doesnt work, go back one and try another shape 
*)

type dir = Up | Down | Left | Right

let dirs = function
  | '|' -> [ Up; Down ]
  | '-' -> [ Left; Right ]
  | 'F' -> [ Down; Right ]
  | '7' -> [ Down; Left ]
  | 'L' -> [ Up; Right ]
  | 'J' -> [ Up; Left ]
  | _ -> []

let step (r, c) = function
  | Up -> (r - 1, c)
  | Down -> (r + 1, c)
  | Left -> (r, c - 1)
  | Right -> (r, c + 1)

let opposite = function
  | Up -> Down
  | Down -> Up
  | Left -> Right
  | Right -> Left

let parse input = Util.lines input |> List.map Bytes.of_string |> Array.of_list

let get grid (r, c) =
  if r < 0 || r >= Array.length grid || c < 0 || c >= Bytes.length grid.(0) then
    '#'
  else Bytes.get grid.(r) c

type link = Yes | No | Unknown

let link grid pos d =
  match get grid (step pos d) with
  | '.' -> Unknown
  | '#' -> No
  | t -> if List.mem (opposite d) (dirs t) then Yes else No

let shapes = [ '|'; '-'; 'F'; '7'; 'L'; 'J' ]

let fits grid pos shape =
  List.for_all
    (fun d ->
      match (List.mem d (dirs shape), link grid pos d) with
      | true, No | false, Yes -> false
      | _ -> true)
    [ Up; Down; Left; Right ]

let candidates grid pos = List.filter (fits grid pos) shapes

let damaged grid =
  Array.to_seq grid
  |> Seq.mapi (fun r row ->
      Bytes.to_seqi row
      |> Seq.filter_map (fun (c, t) -> if t = '.' then Some (r, c) else None))
  |> Seq.concat

let try_fill grid (r, c) =
  match candidates grid (r, c) with
  | [ s ] ->
      Bytes.set grid.(r) c s;
      true
  | _ -> false

let pass grid =
  damaged grid
  |> Seq.fold_left (fun changed pos -> try_fill grid pos || changed) false

let rec deduce grid = if pass grid then (deduce [@tailcall]) grid else grid

let cost = function
  | '|' -> 2
  | '-' -> 3
  | 'F' -> 5
  | '7' -> 7
  | 'L' -> 11
  | 'J' -> 13
  | _ -> 0

let print_time grid =
  Array.to_list grid
  |> List.mapi (fun r row ->
      Bytes.to_seqi row
      |> Seq.fold_left
           (fun acc (c, t) -> acc + (cost t * (1 + r + (1000 * c))))
           0)
  |> List.fold_left ( + ) 0

let part1 input = parse input |> deduce |> print_time |> string_of_int
let part2 input = ""
