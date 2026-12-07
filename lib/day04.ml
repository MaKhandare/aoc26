(*
    repeating screams mod to me

    barcode = rgbrgbrgbr

    period = 1
    barcode[0 mod period] = 0: r [ok]
    barcode[1 mod period] = 0: r [x]

    period = 2
    barcode[0 mod period] = 0: r [ok]
    barcode[1 mod period] = 1: g [ok]
    barcode[2 mod period] = 0: r [x]

    period = 3
    barcode[0 mod period] = 0: r [ok]
    barcode[1 mod period] = 1: g [ok]
    barcode[2 mod period] = 2: b [ok]
    barcode[3 mod period] = 0: r [ok]
    barcode[4 mod period] = 1: g [ok]
    barcode[5 mod period] = 2: b [ok]
    ...                          [ok]

    if period = length of barcode, then its just a not repeating one and we
    can stop. so min instructions = period?

    what about those "?"?

    barcode = ?rv

    period = 1
    barcode[0 mod period] = 0: ?
    barcode[1 mod period] = 0: ?

    period = 2
    barcode[0 mod period] = 0: ?
    barcode[1 mod period] = 1: r
    barcode[2 mod period] = 0: ?

    uhh.. so that does not work. need to keep track of the instructions

    period = 1, instructions = [?]
    i=0 barcode ? skip ?                                        instructions = [?]
    i=1 barcode r instructions 1 mod 1 = 0 is ? ->              instructions = [r]
    i=2 barcode v instructions 2 mod 1 = 0 is ? ->              [x]

    period = 2, instructions = [?, ?]
    i=0 barcode ? skip ?                                        instructions = [?, ?]
    i=1 barcode r instructions 1 mod 2 = 1 ->                   instructions = [?, r]
    i=2 barcode v instructions 2 mod 2 = 0 ->                   instructions = [v, r]

    this seems to work, i think?

    so:
    - if barcode is ?, skip it
    - if instructions[i mod period] is ?, change it to barcode[i]
    - if instructions[i mod period] already has a color and its not barcode[i], the period does not work

    ill try that

    ---

    part 2 is the same but with just one fat line

    Part 1: 0.329 ms
    Part 2: 2.265 ms

    ---

    learned about [@tailcall] attribute to make sure a recursive call is really
    a tail call at compile time. if it isnt i get a warning (error in dev
    build)

*)

let fits barcode period =
  let instructions = Bytes.make period '?' in
  let rec aux i =
    if i = String.length barcode then true
    else
      let color = barcode.[i] in
      let slot = i mod period in
      let known = Bytes.get instructions slot in
      match (color, known) with
      | '?', _ -> (aux [@tailcall]) (i + 1)
      | _, '?' ->
          Bytes.set instructions slot color;
          (aux [@tailcall]) (i + 1)
      | _ -> if known = color then (aux [@tailcall]) (i + 1) else false
  in
  aux 0

let min_instructions barcode =
  let rec try_period period =
    if fits barcode period then period else (try_period [@tailcall]) (period + 1)
  in
  try_period 1

let part1 input =
  Util.lines input |> List.map min_instructions |> List.fold_left ( + ) 0 |> string_of_int

let part2 input = Util.lines input |> String.concat "" |> min_instructions |> string_of_int
