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

    UPDATE (~500ms)

        FINALLY a part2 where i was successful again
        asldjlöaskdjaslkdjhaskldhakl

        500ms is a bit slow but ehhh

        reminded me of some sort of maze generator algorithm i played around a few
        years ago

        take grid, run deduce on it. this is the starting point.

        then the search:
        - pick the . with the fewest candidates. (less guessing needed)
        - try its candidates one by one, each on a copy of the grid. if a guess
          breaks, just throw the copy away
        - after placing a shape, only recheck its 4 neighbours with a queue. if one
          has exactly one candidate left, set it and queue its neighbours too.
          running the full deduce after every guess was way too slow (still not done
          after 5 minutes oof)
        - a guess breaks if a . has no candidates left, or if a loop closes that
          is smaller than the whole board
        - if all candidates of a tile break, return None and the caller tries its
          next shape. thats the "go back one" from my thoughts above
        - no . left -> done

        i had trouble copying the grid with Array.copy because its copy shares the
        same rows. so i used Array.map Bytes.copy. that was very annoying

        List.find_map stops at the first Some, perfect for "try until one works"

        also learned about custom exceptions to jump out when a guess breaks

        maybe ill clean it up someday or make it faster. maybe. probably not lol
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

exception Broken

let copy grid = Array.map Bytes.copy grid

let tiles grid =
  Array.fold_left
    (fun acc row ->
      acc + Bytes.fold_left (fun n t -> if t = '#' then n else n + 1) 0 row)
    0 grid

let loop_length grid start =
  let rec walk pos came n =
    if n > 0 && pos = start then Some n
    else
      match List.filter (fun d -> Some d <> came) (dirs (get grid pos)) with
      | d :: _ when List.mem (opposite d) (dirs (get grid (step pos d))) ->
          (walk [@tailcall]) (step pos d) (Some (opposite d)) (n + 1)
      | _ -> None
  in
  walk start None 0

let place grid total pos shape =
  let queue = Queue.create () in
  let set ((r, c) as pos) shape =
    Bytes.set grid.(r) c shape;
    (match loop_length grid pos with
    | Some n when n < total -> raise Broken
    | _ -> ());
    List.iter (fun d -> Queue.push (step pos d) queue) [ Up; Down; Left; Right ]
  in
  let rec drain () =
    match Queue.take_opt queue with
    | None -> ()
    | Some pos ->
        (if get grid pos = '.' then
           match candidates grid pos with
           | [] -> raise Broken
           | [ s ] -> set pos s
           | _ -> ());
        drain ()
  in
  set pos shape;
  drain ()

let pick grid =
  damaged grid
  |> Seq.map (fun pos -> (pos, candidates grid pos))
  |> Seq.fold_left
       (fun best (pos, cands) ->
         match best with
         | Some (_, b) when List.length b <= List.length cands -> best
         | _ -> Some (pos, cands))
       None

let rec search total grid =
  match pick grid with
  | None -> Some grid
  | Some (pos, cands) ->
      cands
      |> List.find_map (fun shape ->
          let g = copy grid in
          match place g total pos shape with
          | () -> search total g
          | exception Broken -> None)

let part2 input =
  let grid = parse input |> deduce in
  match search (tiles grid) grid with
  | Some g -> print_time g |> string_of_int
  | None -> failwith "i messed up somewhere"
