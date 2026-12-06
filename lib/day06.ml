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

*)

let part1 input = 0
let part2 input = 0
