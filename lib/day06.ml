(*
    looks like a graph problem to me.
    take the input, build a graph out of it and then look for the middle.

    big question is, how to find the middle?

    4--9--2
    |  |  |
    1--6--5
    |  |  |
    3--8--7

    first thought that its the node with the most amount (4) of edges. but i dont
    think it works when the grid is bigger


    4--9--2--4--9
    |  |  |  |  |
    1--6--5--1--6
    |  |  |  |  |
    3--8--7--3--8
    |  |  |  |  |
    3--8--7--3--8
    |  |  |  |  |
    3--8--7--3--8

    ya. doesnt work because once it gets bigger, you have multiple nodes with
    max edges

    --- 

    what do i know about the nodes?
    - nodes at the border have 3 neighbors
    - nodes at corner have 2 neighbors
    - nodes in the "inner" section have 4 neighbors

    if i just remove corners and borders i get a new grid with new borders and
    edges. if i repeat that, i should eventually have only 1
    node left and that should be the middle one. manual try with 5x5:

    4--9--2--4--9
    |  |  |  |  |
    1--6--5--1--6
    |  |  |  |  |
    3--8--7--3--8
    |  |  |  |  |
    3--8--7--3--8
    |  |  |  |  |
    3--8--7--3--8


      |  |  |  
    --6--5--1--
      |  |  |  
    --8--7--3--
      |  |  |  
    --8--7--3--
      |  |  |  

      |  
    --7--
      |  

    ---

    Part1: ~1.1ms

    annoying mistake on my part: when i remove the borders, i also have to
    remove them from the neighbors set.. otherwise the inner lights still count
    them and keep 4 neighbors, and they never become a border

    --- 

    Part2: uhhh what

    part2 needs real coordinates now. not sure how to get the x y values from
    the graph.
    if i do breadth first search from any corner which is (0,0), i only get
    distances from that one corner.. hmm. not sure how to proceed. i feel like
    im close but something is missing

    if i had the x y positions, then i could try out all rotations and flips
    and see if id 1,2,3 fit, i think
*)

module IntSet = Set.Make (Int)

let parse_line line =
  match String.split_on_char '-' line with
  | [ light; rest ] ->
      ( int_of_string light,
        String.split_on_char ',' rest |> List.map int_of_string )
  | _ -> failwith ("messed up: " ^ line)

let build_graph input =
  let graph = Hashtbl.create 1024 in

  let connect a b =
    let old = Option.value (Hashtbl.find_opt graph a) ~default:IntSet.empty in
    Hashtbl.replace graph a (IntSet.add b old)
  in

  Util.lines input |> List.map parse_line
  |> List.iter (fun (light, others) ->
      List.iter
        (fun other ->
          connect light other;
          connect other light)
        others);
  graph

let remove_borders_corners graph =
  let border =
    Hashtbl.fold
      (fun light neighbours acc ->
        if IntSet.cardinal neighbours < 4 then light :: acc else acc)
      graph []
  in

  List.iter
    (fun light ->
      IntSet.iter
        (fun n ->
          match Hashtbl.find_opt graph n with
          | Some ns -> Hashtbl.replace graph n (IntSet.remove light ns)
          | None -> ())
        (Hashtbl.find graph light))
    border;
  List.iter (Hashtbl.remove graph) border

let rec find_middle graph =
  if Hashtbl.length graph = 1 then
    Hashtbl.to_seq_keys graph |> List.of_seq |> List.hd
  else (
    remove_borders_corners graph;
    (find_middle [@tailcall]) graph)

let part1 input = build_graph input |> find_middle |> string_of_int
let part2 input = ""
