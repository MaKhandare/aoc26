(*
   part1 (~0.03ms):

   start with 0, then 3 rounds of: press every button on every number i have.
   keep the old numbers, because its at most! three presses. a set handles
   counting every number only once. then sum set

   new stuff:
   - variant type for the buttons. some carry data (Mul of int), some dont
     (Oct). match on it in press. exhaustive match is <3

   - %o in Printf gives the octal digits, int_of_string gives it back as a
     normal decimal number

   - Set.Make (Int) is a functor: a module that takes a module and builds a new
     one (IntSet). something like Set<Integer> + a comparison func from an
     interface in other languages i think
*)

module IntSet = Set.Make (Int)

type button =
  | Append of int
  | Mul of int
  | Div of int
  | Replace of char * char
  | Oct
  | Bksp

let press button value =
  match button with
  | Append a ->
      if value = 0 then a
      else int_of_string (string_of_int value ^ string_of_int a)
  | Mul a -> value * a
  | Div a -> value / a
  | Replace (from, into) ->
      string_of_int value
      |> String.map (fun c -> if c = from then into else c)
      |> int_of_string
  | Oct -> int_of_string (Printf.sprintf "%o" value)
  | Bksp -> value / 10

let parse command =
  let s = String.sub command 1 (String.length command - 2) in
  let rest () = int_of_string (String.sub s 1 (String.length s - 1)) in
  match s with
  | "oct" -> Oct
  | "bksp" -> Bksp
  | _ when s.[0] = '*' -> Mul (rest ())
  | _ when s.[0] = '/' -> Div (rest ())
  | _ when String.contains s '>' -> Replace (s.[0], s.[3])
  | _ -> Append (int_of_string s)

let step buttons reachable =
  IntSet.fold
    (fun value acc ->
      List.fold_left (fun acc b -> IntSet.add (press b value) acc) acc buttons)
    reachable reachable

let rec repeat n f x = if n = 0 then x else (repeat [@tailcall]) (n - 1) f (f x)

let part1 input =
  let buttons =
    String.trim input |> String.split_on_char ' ' |> List.map parse
  in
  IntSet.singleton 0 |> repeat 3 (step buttons) |> fun s ->
  IntSet.fold ( + ) s 0

let part2 input = 0
