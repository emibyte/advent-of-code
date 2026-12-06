open Aoc_2026

let barcodes =
  In_channel.with_open_text "inputs/day4.txt" In_channel.input_lines
  |> List.map (fun s -> String.trim s |> String.to_seq |> List.of_seq)

(* NOTE(emi): literally a test LOL *)
let _test_instructions instructions barcode =
  let capacity = Array.length instructions in
  let get_instr i = instructions.(i mod capacity) in
  let matches src dst = src = dst || dst = '?' in
  Pervasives.foldi
    (fun idx acc instr -> acc && matches (get_instr idx) instr)
    true barcode

let rec min_length barcode k =
  let columns = Array.init k (fun _ -> []) in
  List.iteri
    (fun i elt -> columns.(i mod k) <- elt :: columns.(i mod k))
    barcode;
  let found =
    Array.fold_left
      (fun acc col ->
        let _, col_fine =
          List.fold_left
            (fun (prev_char, all_same) instr ->
              let next_prev = if instr != '?' then instr else prev_char in
              ( next_prev,
                all_same && (prev_char = '?' || instr = prev_char || instr = '?')
              ))
            (List.nth col 0, true)
            col
        in
        acc && col_fine)
      true columns
  in
  if found then Some k
  else if k <= List.length barcode then min_length barcode (k + 1)
  else None

let solve barcodes =
  List.fold_left
    (fun acc barcode ->
      match min_length barcode 1 with Some count -> acc + count | None -> acc)
    0 barcodes

let () = Printf.printf "Part 1: %d\n" (solve barcodes)
let long_barcode = List.concat barcodes

let () =
  Printf.printf "Part 2: %d\n"
    (Option.fold ~some:Fun.id ~none:0 (min_length long_barcode 1))
