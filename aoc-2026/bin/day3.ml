open Aoc_2026

let grid =
  In_channel.with_open_text "inputs/day3.txt" In_channel.input_lines
  |> List.map (fun s -> String.to_seq s |> List.of_seq)

(* let grid = *)
(*   [ *)
(*     "#..#..#"; "......."; "......."; "#..#..#"; "......."; "......."; "#..#..#"; *)
(*   ] *)
(*   |> List.map (fun s -> String.to_seq s |> List.of_seq) *)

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

let solve_part_one grid =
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
  let rotated_count = ref 0 in
  let count =
    TreeSet.fold
      (fun t1 acc ->
        TreeSet.fold
          (fun t2 acc' ->
            let found_grid_aligned_square =
              is_square t1 t2 && are_other_points_in t1 t2
            in
            if found_grid_aligned_square then acc' + 1 else acc')
          trees acc)
      trees 0
  in
  (count / 4) + (!rotated_count / 8)

let () = Printf.printf "Part one: %d\n" (solve_part_one grid)

(*
   every square thats not grid aligned should become grid-aligned when rotated 90 degrees clockwise or counter-clockwise

   so i gotta assume two points that i have are a side of a rotated square and rotate them clockwise and counter-clockwise
   and then check if its a grid-aligned square i guess???

   nvm thats wrong, we get the vector to walk to the second point and from there we have to rotate 90 degrees
   but walk the same distance and see if we what we hit is a tree and then again??

   how do i rotate?
   
   (x1, y1) and (x2, y2) -> (x2 - x1, y2 - y1) is the vector of the side
   (0, 2) and (4, 0)     -> (4, -2)
   rotating that gives me either (-dy, dx) or (dy, -dx) where dx = x2 - x1 and dy = y2 - y1
   so i have to walk twice along either of those and check if the points i land on are in the set

   t1 = (0,0) t2 = (1,0) dx = 1 dy = 0
   fourth = (1, -1) third = (0, -1)

   third = (1, 1) fourth = (0, 1)
*)

let _count_rotated_squares (x1, y1) (x2, y2) trees =
  let open Trees in
  let dx = x2 - x1 in
  let dy = y2 - y1 in
  let third_tree_clockwise = (x2 + dy, y2 - dx) in
  let fourth_tree_clockwise = (x1 + dy, y1 - dx) in
  let clockwise_square =
    TreeSet.mem third_tree_clockwise trees
    && TreeSet.mem fourth_tree_clockwise trees
  in
  let third_tree_counterclockwise = (x2 - dy, y2 + dx) in
  let fourth_tree_counterclockwise = (x1 - dy, y1 + dx) in
  let counterclockwise_square =
    TreeSet.mem third_tree_counterclockwise trees
    && TreeSet.mem fourth_tree_counterclockwise trees
  in
  if clockwise_square && counterclockwise_square then 2
  else if clockwise_square || counterclockwise_square then 1
  else 0

let solve_part_two grid =
  let open Trees in
  let trees = parse grid in
  let count =
    TreeSet.fold
      (fun t1 acc ->
        TreeSet.fold
          (fun t2 acc' ->
            if t1 <> t2 then _count_rotated_squares t1 t2 trees + acc' else acc')
          trees acc)
      trees 0
  in
  count / 8

let () = Printf.printf "Part two: %d\n" (solve_part_two grid)
