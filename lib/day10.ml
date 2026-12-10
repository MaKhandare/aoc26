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

let shelter_distance grid start =
  let seen = Hashtbl.create 1024 in
  let queue = Queue.create () in
  Queue.push (start, 0) queue;
  Hashtbl.replace seen start ();
  let rec loop () =
    match Queue.take_opt queue with
    | None -> failwith "no shelter found? this shouldnt happen lol"
    | Some ((r, c), dist) when grid.(r).[c] = 'S' -> dist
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
      robots grid |> List.map (shelter_distance grid) |> List.fold_left ( + ) 0)
  |> List.fold_left ( * ) 1 |> string_of_int

let move grid (r, c) (dr, dc) =
  if grid.(r + dr).[c + dc] = '#' then (r, c) else (r + dr, c + dc)

let all_sheltered grid robots =
  List.for_all (fun (r, c) -> grid.(r).[c] = 'S') robots

let broadcast_distance grid start =
  let seen = Hashtbl.create 1024 in
  let queue = Queue.create () in
  Queue.push (start, 0) queue;
  Hashtbl.replace seen start ();
  let rec loop () =
    match Queue.take_opt queue with
    | None -> failwith "no shelter found?"
    | Some (robots, dist) when all_sheltered grid robots -> dist
    | Some (robots, dist) ->
        List.iter
          (fun dir ->
            let next = List.map (fun pos -> move grid pos dir) robots in
            if not (Hashtbl.mem seen next) then begin
              Hashtbl.replace seen next ();
              Queue.push (next, dist + 1) queue
            end)
          [ (-1, 0); (1, 0); (0, -1); (0, 1) ];
        loop ()
  in
  loop ()

let part2 input =
  blocks input
  |> List.map (fun block ->
      let grid = Array.of_list block in
      broadcast_distance grid (robots grid))
  |> List.fold_left ( * ) 1 |> string_of_int
