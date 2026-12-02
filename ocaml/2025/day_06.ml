(* @see: https://adventofcode.com/2025/day/6 *)
let parse input =
  input |> Core.String.split_lines
  |> List.map (fun line -> Core.String.split ~on:' ' line)
  |> List.rev
  |> function
  | h :: t -> (h, List.map (fun line -> Array.of_list line) (List.rev t))
  | [] -> failwith "Invalid input"

let solve_part_one input =
  let ops, values = parse input in
  let acc = ref 0 in
  let length = List.length ops in
  for i = 0 to length do
    let operator = List.nth ops 0 in 
    acc := !acc + List.fold_left (fun acc value -> if operator = "*" then )


let solve_part_two _ = 0

let solve input =
  let solution1 = solve_part_one input and solution2 = solve_part_two input in
  Printf.sprintf "Solution 1: %d\nSolution 2: %d\n" solution1 solution2
