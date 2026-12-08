open Aoc2026
open Owl
module StringMap = Map.Make (String)

type instruction =
  | At of int * int
  | From of int * int * string
  | Between of string * string

let parse_instruction s =
  let parse_coords s =
    match String.split_first ~sep:"," s with
    | Some (x, y) -> (int_of_string x, int_of_string y)
    | None -> failwith "invalid input"
  in
  match String.split_all ~sep:" " s with
  | [ key; "is"; "at"; coords ] ->
      let x, y = parse_coords coords in
      (key, At (x, y))
  | [ key; "is"; coords; "from"; key1 ] ->
      let dx, dy = parse_coords coords in
      (key, From (dx, dy, key1))
  | [ key; "is"; "between"; key1; "and"; key2 ] -> (key, Between (key1, key2))
  | _ -> failwith "invalid input"

let eval input =
  let idx =
    let add u idx =
      if StringMap.mem u idx then idx
      else StringMap.add u (StringMap.cardinal idx) idx
    in
    let fold idx (key, instruction) =
      let idx = add key idx in
      match instruction with
      | At (_, _) -> idx
      | From (_, _, k) -> idx |> add k
      | Between (k1, k2) -> idx |> add k1 |> add k2
    in
    List.fold_left fold StringMap.empty input
  in
  let n = StringMap.cardinal idx in

  let a, bx, by =
    let fold (a, bx, by) (key, instruction) =
      let i_key = StringMap.find key idx in
      match instruction with
      | At (x, y) ->
          ( Array.init n (fun i -> if i = i_key then 1. else 0.) :: a,
            [| float_of_int x |] :: bx,
            [| float_of_int y |] :: by )
      | From (dx, dy, k) ->
          let i_k = StringMap.find k idx in
          ( Array.init n (fun i ->
                if i = i_key then 1. else if i = i_k then -1. else 0.)
            :: a,
            [| float_of_int dx |] :: bx,
            [| float_of_int dy |] :: by )
      | Between (k1, k2) ->
          let i_k1 = StringMap.find k1 idx in
          let i_k2 = StringMap.find k2 idx in
          ( Array.init n (fun i ->
                if i = i_key then 2.
                else if i = i_k1 || i = i_k2 then -1.
                else 0.)
            :: a,
            [| 0. |] :: bx,
            [| 0. |] :: by )
    in
    let a, bx, by = List.fold_left fold ([], [], []) input in
    ( a |> Array.of_list |> Mat.of_arrays,
      bx |> Array.of_list |> Mat.of_arrays,
      by |> Array.of_list |> Mat.of_arrays )
  in

  let x = Linalg.D.linsolve a bx in
  let y = Linalg.D.linsolve a by in

  StringMap.map
    (fun i ->
      ( Mat.get x i 0 |> Float.round |> int_of_float,
        Mat.get y i 0 |> Float.round |> int_of_float ))
    idx

let solve1 input = eval input |> StringMap.find "SHOVEL"
let solve2 input = eval input |> StringMap.find "X"

let () =
  let input = read_lines () |> List.map parse_instruction in
  let x, y = solve1 input in
  Printf.printf "%d,%d\n" x y;
  let x, y = solve2 input in
  Printf.printf "%d,%d\n" x y
