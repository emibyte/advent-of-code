open Aoc_2026

let grid =
  In_channel.with_open_text "inputs/day3.txt" In_channel.input_lines
  |> List.map (fun s -> String.to_seq s |> List.of_seq)

module Trees = struct
  module TreePos = struct
    type t = int * int

    let compare = Stdlib.compare
  end

  module TreeSet = Set.Make (TreePos)

  type t = TreeSet.t

  let parse (grid : char list list) : t =
    let set = TreeSet.empty in
    Pervasives.foldi
      (fun row_idx acc row ->
        Pervasives.foldi
          (fun col_idx acc' c ->
            if c = '#' then TreeSet.add (col_idx, row_idx) acc' else acc')
          acc row)
      set grid
end

let solve grid =
  let open Trees in
  let trees = parse grid in
  let is_square (x1, y1) (x2, y2) =
    let d1 = abs (x1 - x2) in
    let d2 = abs (y1 - y2) in
    d1 = d2 && d2 > 0
  in
  let are_other_points_in (x1, y1) (x2, y2) =
    TreeSet.mem (x2, y1) trees && TreeSet.mem (x1, y2) trees
  in
  let count =
    TreeSet.fold
      (fun t1 acc ->
        TreeSet.fold
          (fun t2 acc' ->
            if is_square t1 t2 && are_other_points_in t1 t2 then acc' + 1
            else acc')
          trees acc)
      trees 0
  in
  count / 4

let () = Printf.printf "Part one: %d\n" (solve grid)

(*
   every square thats not grid aligned should become grid-aligned when rotated 90 degrees clockwise or counter-clockwise

   so i gotta assume two points that i have are a side of a rotated square and rotate them clockwise and counter-clockwise
   and then check if its a grid-aligned square i guess???

   how do i rotate?
   
*)
