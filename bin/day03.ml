let is_square input points =
  points
  |> Array.fold_left
       (fun acc (i, j) ->
         acc && 0 <= i
         && i < Array.length input
         && 0 <= j
         && j < Array.length input.(0)
         && input.(i).(j) = '#')
       true

let solve1 input =
  let n = Array.length input in
  let m = Array.length input.(0) in
  let ans = ref 0 in
  for i1 = 0 to n - 1 do
    for j1 = 0 to m - 1 do
      for di = 1 to n - i1 do
        if
          is_square input
            [| (i1, j1); (i1 + di, j1); (i1 + di, j1 + di); (i1, j1 + di) |]
        then incr ans
        else ()
      done
    done
  done;
  !ans

let solve2 input =
  let n = Array.length input in
  let m = Array.length input.(0) in
  let ans = ref 0 in
  for i1 = 0 to n - 1 do
    for j1 = 0 to m - 1 do
      for di = 1 to n - i1 do
        for dj = 0 to m - j1 do
          if
            is_square input
              [|
                (i1, j1);
                (i1 + di, j1 + dj);
                (i1 + di - dj, j1 + dj + di);
                (i1 - dj, j1 + di);
              |]
          then incr ans
          else ()
        done
      done
    done
  done;
  !ans

let () =
  let input =
    Aoc2026.read_lines ()
    |> List.map (fun s -> String.to_seq s |> Array.of_seq)
    |> Array.of_list
  in
  let solution1 = solve1 input in
  let solution2 = solve2 input in
  Printf.printf "%d\n%d\n" solution1 solution2
