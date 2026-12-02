type color = Red | Orange | Yellow | Green | Blue | Violet

let parse_color c =
  match c with
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | _ -> failwith "invalid color"

let distance c1 c2 =
  let index c =
    match c with
    | Red -> 0
    | Orange -> 1
    | Yellow -> 2
    | Green -> 3
    | Blue -> 4
    | Violet -> 5
  in
  let i1 = index c1 in
  let i2 = index c2 in
  let d = (6 + i2 - i1) mod 6 in
  if d = 0 then 6 else d

let solve1 input =
  let rec loop current remaining =
    match remaining with
    | [] -> 0
    | next :: remaining -> distance current next + loop next remaining
  in
  loop Red input

let solve2 input =
  input
  |> List.sort (fun c1 c2 ->
      let d1 = distance Red c1 in
      let d2 = distance Red c2 in
      compare d2 d1)
  |> solve1

let () =
  let input =
    read_line () |> String.to_seq |> Seq.map parse_color |> List.of_seq
  in
  let solution1 = solve1 input in
  let solution2 = solve2 input in
  Printf.printf "%d\n%d\n" solution1 solution2
