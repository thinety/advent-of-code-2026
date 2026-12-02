let solve input f =
  let open Iter in
  of_list input |> count
  |> sort ~cmp:(fun (x1, n1) (x2, n2) -> (f compare) n1 n2)
  |> take 3
  |> fold (fun acc (x, n) -> acc * x) 1

let solve1 input = solve input Fun.flip
let solve2 input = solve input Fun.id

let () =
  let input = Aoc2026.read_lines () |> List.map int_of_string in
  let solution1 = solve1 input in
  let solution2 = solve2 input in
  Printf.printf "%d\n%d\n" solution1 solution2
