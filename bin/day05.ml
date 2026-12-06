module IntSet = Set.Make (Int)

type key =
  | Replace of char * char
  | Append of int
  | Multiply of int
  | Divide of int
  | Octal
  | Backspace

let parse_keys input =
  let open Angstrom in
  let is_digit = function '0' .. '9' -> true | _ -> false in
  let is_whitespace = function ' ' -> true | _ -> false in
  let replace =
    both (satisfy is_digit <* string "->") (satisfy is_digit) >>| fun (x, y) ->
    Replace (x, y)
  in
  let append =
    satisfy is_digit >>| String.of_char >>| int_of_string >>| fun x -> Append x
  in
  let multiply =
    char '*' *> take_while1 is_digit >>| int_of_string >>| fun x -> Multiply x
  in
  let divide =
    char '/' *> take_while1 is_digit >>| int_of_string >>| fun x -> Divide x
  in
  let octal = string "oct" *> return Octal in
  let backspace = string "bksp" *> return Backspace in
  let key = choice [ replace; append; multiply; divide; octal; backspace ] in
  let keys = sep_by (take_while is_whitespace) (char '[' *> key <* char ']') in
  match parse_string ~consume:All keys input with
  | Ok keys -> keys
  | Error err -> failwith err

let eval x key =
  match key with
  | Replace (a, b) ->
      string_of_int x |> String.to_seq
      |> Seq.map (fun c -> if c = a then b else c)
      |> String.of_seq |> int_of_string
  | Append a -> (x * 10) + a
  | Multiply a -> x * a
  | Divide a -> x / a
  | Octal -> Printf.sprintf "%o" x |> int_of_string
  | Backspace -> x / 10

let solve1 input =
  let seen = ref IntSet.empty in
  let rec dfs l x =
    seen := IntSet.add x !seen;
    match l with
    | l when l < 3 ->
        let for_each key = dfs (l + 1) (eval x key) in
        List.iter for_each input
    | _ -> ()
  in
  dfs 0 0;
  IntSet.fold ( + ) !seen 0

let solve2 input =
  let seen = ref IntSet.empty in
  let rec dfs x =
    match x with
    | x when (not @@ IntSet.mem x !seen) && x < 10000 ->
        seen := IntSet.add x !seen;
        let for_each key = dfs (eval x key) in
        List.iter for_each input
    | _ -> ()
  in
  dfs 0;
  IntSet.fold ( + ) !seen 0

let () =
  let input = read_line () |> parse_keys in
  let solution1 = solve1 input in
  let solution2 = solve2 input in
  Printf.printf "%d\n%d\n" solution1 solution2
