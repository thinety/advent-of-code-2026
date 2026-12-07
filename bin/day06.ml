open Aoc2026
module IntMap = Map.Make (Int)

let parse_graph lines =
  let fold_line graph line =
    let u, vs =
      match String.split_first ~sep:"-" line with
      | Some (u, vs) ->
          ( u |> int_of_string,
            vs |> String.split_all ~sep:"," |> List.map int_of_string )
      | None -> failwith "invalid input"
    in
    let fold_v graph v =
      let add_edge u v =
        IntMap.update u
          (Option.value ~default:[] %> (fun vs -> v :: vs) %> Option.some)
      in
      graph |> add_edge u v |> add_edge v u
    in
    List.fold_left fold_v graph vs
  in
  List.fold_left fold_line IntMap.empty lines

let coords graph =
  let neighbors u = IntMap.find u graph in

  (* first we find one of the corners *)
  let corner =
    graph |> IntMap.to_seq
    |> Seq.find (fun (_, vs) -> List.length vs = 2)
    |> Option.get |> Pair.fst
  in

  (* then we get the first horizontal line in order *)
  let line =
    let rec loop p u x =
      let rest =
        let vs = neighbors u in
        if List.length vs = 2 then (* the other corner *)
          []
        else (* node on the edge of the square *)
          let degree v = List.length @@ neighbors v in
          let ok v = v <> p && degree v < 4 in
          let v = List.find ok vs in
          loop u v (x + 1)
      in
      (u, x) :: rest
    in
    (* get an arbitrary neighbor of the corner *)
    let neighbor = neighbors corner |> List.hd in
    (corner, 0) :: loop corner neighbor 1
  in

  (* and finally get coordinates for the entire grid *)
  let rec loop pos line y =
    if List.is_empty line then pos
    else
      let fold_pos pos (u, x) = IntMap.add u (x, y) pos in
      let pos = List.fold_left fold_pos pos line in
      let fold_line line (u, x) =
        let unvisited v = not @@ IntMap.mem v pos in
        match neighbors u |> List.find_opt unvisited with
        | Some v -> (v, x) :: line
        | None -> line
      in
      let line = List.fold_left fold_line [] line in
      loop pos line (y + 1)
  in
  loop IntMap.empty line 0

let fix_orientation pos (u1, (x1, y1)) (u2, (x2, y2)) (u3, (x3, y3)) =
  let fix_orientation_with_fixed_origin pos (u1, p1) (u2, p2) =
    let ok transform =
      let get u = IntMap.find u pos |> transform in
      get u1 = p1 && get u2 = p2
    in
    let transform =
      [
        (fun (x, y) -> (x, y));
        (fun (x, y) -> (x, -y));
        (fun (x, y) -> (-x, y));
        (fun (x, y) -> (-x, -y));
        (fun (x, y) -> (y, x));
        (fun (x, y) -> (y, -x));
        (fun (x, y) -> (-y, x));
        (fun (x, y) -> (-y, -x));
      ]
      |> List.find ok
    in
    IntMap.map transform pos
  in

  (* without loss of generality, we translate u3 to the origin.
     with this, all coordinates are now in the same reference frame *)
  let pos' =
    IntMap.map
      (let xo, yo = IntMap.find u3 pos in
       fun (x, y) -> (x - xo, y - yo))
      pos
  in
  let x1', y1' = (x1 - x3, y1 - y3) in
  let x2', y2' = (x2 - x3, y2 - y3) in

  fix_orientation_with_fixed_origin pos' (u1, (x1', y1')) (u2, (x2', y2'))
  (* before returning, we translate u3 back to its place *)
  |> IntMap.map (fun (x, y) -> (x + x3, y + y3))

let solve1 graph =
  let pos = coords graph in
  let x_max, y_max = IntMap.fold (fun _ pos ans -> max pos ans) pos (0, 0) in
  let x_mid, y_mid = (x_max / 2, y_max / 2) in
  pos |> IntMap.to_seq
  |> Seq.find (fun (_, (x, y)) -> x = x_mid && y = y_mid)
  |> Option.get |> Pair.fst

let solve2 graph =
  let pos = coords graph in
  let pos = fix_orientation pos (1, (47, 30)) (2, (29, 59)) (3, (56, 35)) in
  IntMap.find 2026 pos

let () =
  let input = read_lines () |> parse_graph in
  let ans = solve1 input in
  Printf.printf "%d\n" ans;
  let x, y = solve2 input in
  Printf.printf "%d,%d\n" x y
