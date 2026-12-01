open Aoc_2026.Pervasives

let input =
  In_channel.with_open_text "../inputs/day1.txt" In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter_map int_of_string_opt

(* let () = List.iter (Printf.printf "%d\n") input *)

let solve input cmp =
  let occs = Hashtbl.create (List.length input) in
  let increment key =
    let new_val =
      Option.fold ~none:1 ~some:(( + ) 1) (Hashtbl.find_opt occs key)
    in
    Hashtbl.replace occs key new_val
  in
  (* build occurance table *)
  List.iter increment input;
  Hashtbl.to_seq occs |> List.of_seq
  |> List.sort (fun (_, v1) (_, v2) -> cmp v1 v2)
  |> List.take 3
  |> List.fold_left (fun acc (k, _) -> acc * k) 1

let () = Printf.printf "Part 1: %d\n" (solve input (flip Stdlib.compare))
let () = Printf.printf "Part 2: %d\n" (solve input Stdlib.compare)
