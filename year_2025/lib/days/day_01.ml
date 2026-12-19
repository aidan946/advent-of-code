open Core

type direction =
  | Left
  | Right

type instruction =
  { direction : direction
  ; amount : int
  }

let parse_line line =
  let first_char = line.[0] in
  let rest = String.drop_prefix line 1 in
  let direction =
    match first_char with
    | 'L' -> Left
    | 'R' -> Right
    | c -> failwith (sprintf "Unknown direction: %c" c)
  in
  { direction; amount = Int.of_string rest }
;;

let process_sequence = In_channel.read_lines "inputs/day_01.txt" |> List.map ~f:parse_line

let part_1 =
  process_sequence
  |> List.fold ~init:(50, 0) ~f:(fun (dial_location, zeroes_set) instruction ->
    let new_location =
      match instruction.direction with
      | Left -> (dial_location - instruction.amount) % 100
      | Right -> (dial_location + instruction.amount) % 100
    in
    new_location, if new_location = 0 then zeroes_set + 1 else zeroes_set)
  |> snd
;;

let part_2 =
  process_sequence
  |> List.fold ~init:(50, 0) ~f:(fun (dial_location, zeroes_set) instruction ->
    let new_location, crossings =
      match instruction.direction with
      | Left ->
        ( (dial_location - instruction.amount) % 100
        , (((100 - dial_location) % 100) + instruction.amount) /% 100 )
      | Right ->
        ( (dial_location + instruction.amount) % 100
        , (dial_location + instruction.amount) /% 100 )
    in
    new_location, zeroes_set + crossings)
  |> snd
;;

let solution_1 = print_endline ("Day 01 - Part 01: " ^ string_of_int part_1)
let solution_2 = print_endline ("Day 01 - Part 02: " ^ string_of_int part_2)
