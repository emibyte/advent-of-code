let () = print_endline "surely i will be able to solve this smileyface"

type button =
  | Mul of int
  | Div of int
  | Num of int
  | Replace of char * char
  | Oct
  | Bksp

(* NOTE(emi): for n buttons theres exactly n^3 sequences for 3 presses of the buttons, since on every press u have b choices
   so the total is n^0 + n^1 + n^2 + n^3

   whats the best way to build all the combinations?
   + i need an apply function that works on some state and modifies it
*)

let input =
  In_channel.with_open_text "inputs/day5.txt" In_channel.input_all
  |> String.trim
(* "[9] [*9] [/2] [1->9] [oct] [bksp]" |> String.trim *)

let parse_buttons input =
  let buttons =
    input |> String.split_on_char ' '
    |> List.map (fun s -> String.sub s 1 (String.length s - 2))
  in
  let parse s =
    let l = String.to_seq s |> List.of_seq in
    let get_int ch = Char.code ch - Char.code '0' in
    let aux = function
      | [ '*'; x ] -> Mul (get_int x)
      | [ '/'; x ] -> Div (get_int x)
      | [ x ] -> Num (get_int x)
      | [ x; '-'; '>'; y ] -> Replace (x, y)
      | [ 'o'; 'c'; 't' ] -> Oct
      | [ 'b'; 'k'; 's'; 'p' ] -> Bksp
      | _ -> assert false
    in
    aux l
  in
  List.map parse buttons

let to_octal n =
  let rec aux acc mult x =
    if x = 0 then acc else aux (acc + (x mod 8 * mult)) (mult * 10) (x / 8)
  in
  if n < 0 then -aux 0 1 (-n) else aux 0 1 n

let apply state = function
  | Mul x -> state * x
  | Div x -> state / x
  | Num x -> (state * 10) + x
  | Replace (src, dst) ->
      Int.to_string state
      |> String.map (fun c -> if c = src then dst else c)
      |> int_of_string
  | Oct -> to_octal state
  | Bksp ->
      let stringified = Int.to_string state in
      let n = String.length stringified in
      if n = 1 then 0 else String.sub stringified 0 (n - 1) |> int_of_string

module IntSet = Set.Make (Int)

let step buttons set f =
  IntSet.fold
    (fun num acc ->
      let seq = List.map (fun b -> f num b) buttons |> List.to_seq in
      IntSet.add_seq seq acc)
    set set

let solve buttons =
  let nums = IntSet.add 0 IntSet.empty in
  let one_press = step buttons nums apply in
  let two_presses = step buttons one_press apply in
  let three_presses = step buttons two_presses apply in
  IntSet.fold (fun i acc -> acc + i) three_presses 0

let () = Printf.printf "Part 1: %d\n" (solve (parse_buttons input))

let apply_digit_aware state op =
  let check_digits cur =
    if string_of_int cur |> String.length > 4 then state else cur
  in
  match op with
  | Mul x -> check_digits (state * x)
  | Div x -> check_digits (state / x)
  | Num x -> check_digits ((state * 10) + x)
  | Replace (src, dst) ->
      Int.to_string state
      |> String.map (fun c -> if c = src then dst else c)
      |> int_of_string |> check_digits
  | Oct -> to_octal state |> check_digits
  | Bksp ->
      let stringified = Int.to_string state in
      let n = String.length stringified in
      if n = 1 then 0
      else String.sub stringified 0 (n - 1) |> int_of_string |> check_digits

let rec explore set buttons =
  let step_result = step buttons set apply_digit_aware in
  if IntSet.equal set step_result then set else explore step_result buttons

let solve_part_two buttons =
  let final = explore (IntSet.singleton 0) buttons in
  IntSet.fold ( + ) final 0

let () = Printf.printf "Part two %d\n" (solve_part_two (parse_buttons input))
