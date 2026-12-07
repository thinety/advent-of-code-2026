open Aoc2026

type color = Red | Orange | Yellow | Green | Blue | Violet | Any

let parse_color c =
  match c with
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | '?' -> Any
  | _ -> failwith "invalid color"

let solve barcode =
  let rec loop len =
    let stencil = Array.make len Any in
    let rec okay i barcode =
      match barcode with
      | [] -> true
      | color :: barcode ->
          if stencil.(i) = color || stencil.(i) = Any || color = Any then (
            if stencil.(i) = Any then stencil.(i) <- color;
            okay ((i + 1) mod len) barcode)
          else false
    in
    if okay 0 barcode then len else loop (len + 1)
  in
  loop 1

let solve1 input = input |> List.map solve |> List.fold_left ( + ) 0
let solve2 input = input |> List.concat |> solve

let () =
  let input =
    read_lines ()
    |> List.map (fun line ->
        line |> String.to_seq |> Seq.map parse_color |> List.of_seq)
  in
  let ans = solve1 input in
  Printf.printf "%d\n" ans;
  let ans = solve2 input in
  Printf.printf "%d\n" ans
