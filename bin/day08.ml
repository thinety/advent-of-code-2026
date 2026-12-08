open Aoc2026

let parse input =
  match List.map (String.split_all ~sep:" ") input with
  | [
   [ "Seed:"; seed ];
   [ "Password"; "start:"; start ];
   [ "Password"; "length:"; length ];
  ] ->
      (seed, int_of_string start, int_of_string length)
  | _ -> failwith "invalid input"

let gen seed =
  let s = seed |> String.to_seq |> Dynarray.of_seq in
  let curr = ref 0 in
  let step = ref 0 in
  let rec seq () =
    if !curr < Dynarray.length s then (
      let i = !curr in
      incr curr;
      Seq.Cons (Dynarray.get s i, seq))
    else
      let i = !step in
      incr step;
      for j = 0 to i do
        Dynarray.add_last s (Dynarray.get s ((2 * i) - j))
      done;
      seq ()
  in
  seq

let get_char seed pos =
  let k = String.length seed in
  let length step = k + ((1 + step) * step / 2) in

  let rec loop i =
    if i <= k then String.get seed (i - 1)
    else
      let rec binary_search lo hi =
        if lo >= hi then lo
        else
          let mi = (lo + hi) / 2 in
          if length mi >= i then binary_search lo mi
          else binary_search (mi + 1) hi
      in
      let rec hi x = if length x >= i then x else hi @@ Int.shift_left x 1 in
      let step = binary_search 1 (hi 1) in
      loop @@ (step + length step - i)
  in
  loop pos

let solve1 (seed, start, length) =
  let s = gen seed in
  s |> Seq.drop (start - 1) |> Seq.take length |> String.of_seq

let solve2 (seed, start, length) =
  let rec seq a n () =
    if n = 0 then Seq.Nil else Seq.Cons (a, seq (a + 1) (n - 1))
  in
  seq (start + 100000000000000) length
  |> Seq.map (get_char seed)
  |> String.of_seq

let () =
  let input = read_lines () |> parse in
  let ans = solve1 input in
  Printf.printf "%s\n" ans;
  let ans = solve2 input in
  Printf.printf "%s\n" ans
