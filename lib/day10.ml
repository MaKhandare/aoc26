(*
    part1(~0.4ms):
        simple bfs for each robot

    part2:
        aw. every instruction now moves every robot.
        first approach: just do bfs again and see what happens..

        well.. this has been running for 10 minutes now and my mac is starting
        to sweat.

        i think A* will be the solution to this. does manhattan distance for
        heuristic make sense for a maze?
        maybe euclidean distance? i think euclidean might be even worse. maybe
        compute the distance via bfs from part 1? will try all of them
        probably. shouldnt be a lot of changes

    UPDATE (~82s):

        A* with manhattan distance works! 82s is slow but it finishes now!

        instead of a queue it always takes the state with the lowest f = g + h
        next:
        - g = instructions so far
        - h = how many are still needed at least: the farthest robot to its
          shelter. max because one instruction moves all robots at once

        no priority queue in ocaml, so buckets: hashtbl f -> states with that
        f. start at the lowest f, go to f + 1 when a bucket is empty

        best = hashtbl state -> fewest instructions found so far. a state can
        be found again on a shorter way, then it gets pushed again and the old
        copy is skipped when it comes out

        why still slow:
        - manhattan distance ignores walls, so h is way too low in a maze and
          A* has to look at a lot of states i think

    UPDATE 2 (~ :( ):

        A* with euclidean distance. this takes much longer. was kinda expecting
        this, but it is much worse than i imagined. it has been running for 5
        minutes now and still is not done.
*)

let blocks s =
  List.fold_right
    (fun line acc ->
      match acc with
      | _ when line = "" -> [] :: acc
      | current :: rest -> (line :: current) :: rest
      | [] -> [ [ line ] ])
    (Util.lines s) [ [] ]

let robots grid =
  Array.to_list grid
  |> List.mapi (fun r row ->
      String.to_seqi row
      |> Seq.filter_map (fun (c, t) -> if t = '@' then Some (r, c) else None)
      |> List.of_seq)
  |> List.concat

let nearest_shelter grid start =
  let seen = Hashtbl.create 1024 in
  let queue = Queue.create () in
  Queue.push (start, 0) queue;
  Hashtbl.replace seen start ();
  let rec loop () =
    match Queue.take_opt queue with
    | None -> failwith "no shelter found? this shouldnt happen lol"
    | Some (((r, c) as pos), dist) when grid.(r).[c] = 'S' -> (pos, dist)
    | Some ((r, c), dist) ->
        List.iter
          (fun next ->
            let nr, nc = next in
            if grid.(nr).[nc] <> '#' && not (Hashtbl.mem seen next) then begin
              Hashtbl.replace seen next ();
              Queue.push (next, dist + 1) queue
            end)
          [ (r - 1, c); (r + 1, c); (r, c - 1); (r, c + 1) ];
        loop ()
  in
  loop ()

let part1 input =
  blocks input
  |> List.map (fun block ->
      let grid = Array.of_list block in
      robots grid
      |> List.map (fun pos -> snd (nearest_shelter grid pos))
      |> List.fold_left ( + ) 0)
  |> List.fold_left ( * ) 1 |> string_of_int

let move grid (r, c) (dr, dc) =
  if grid.(r + dr).[c + dc] = '#' then (r, c) else (r + dr, c + dc)

let all_sheltered grid robots =
  List.for_all (fun (r, c) -> grid.(r).[c] = 'S') robots

let manhattan (r1, c1) (r2, c2) = abs (r1 - r2) + abs (c1 - c2)

let euclidean (r1, c1) (r2, c2) =
  let dr = float_of_int (r1 - r2) and dc = float_of_int (c1 - c2) in
  Float.to_int (Float.sqrt ((dr *. dr) +. (dc *. dc)))

let estimate dist shelters robots =
  List.fold_left2 (fun m pos s -> max m (dist pos s)) 0 robots shelters

let broadcast_distance dist grid start =
  let shelters = List.map (fun pos -> fst (nearest_shelter grid pos)) start in
  let h = estimate dist shelters in
  let best = Hashtbl.create 1024 in
  let buckets = Hashtbl.create 64 in

  let push robots g =
    Hashtbl.replace best robots g;
    let f = g + h robots in
    let bucket = Option.value (Hashtbl.find_opt buckets f) ~default:[] in
    Hashtbl.replace buckets f ((robots, g) :: bucket)
  in

  let rec loop f =
    match Hashtbl.find_opt buckets f with
    | None | Some [] -> (loop [@tailcall]) (f + 1)
    | Some ((robots, g) :: rest) ->
        Hashtbl.replace buckets f rest;
        if Hashtbl.find best robots < g then (loop [@tailcall]) f
        else if all_sheltered grid robots then g
        else begin
          List.iter
            (fun dir ->
              let next = List.map (fun pos -> move grid pos dir) robots in
              match Hashtbl.find_opt best next with
              | Some old when old <= g + 1 -> ()
              | _ -> push next (g + 1))
            [ (-1, 0); (1, 0); (0, -1); (0, 1) ];
          (loop [@tailcall]) f
        end
  in
  push start 0;
  loop (h start)

let solve dist input =
  blocks input
  |> List.map (fun block ->
      let grid = Array.of_list block in
      broadcast_distance dist grid (robots grid))
  |> List.fold_left ( * ) 1 |> string_of_int

let part2 input = solve manhattan input
(* let part2 input = solve euclidean input *)
