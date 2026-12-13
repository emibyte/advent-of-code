let () = print_endline "yay graphs"
let input = In_channel.with_open_text "inputs/day6.txt" In_channel.input_lines

module Graph = Map.Make (Int)
module IntSet = Set.Make (Int)

let parse_line line graph =
  let id, conns =
    match String.split_on_char '-' line with
    | [ id; lst ] ->
        ( int_of_string id,
          List.map int_of_string (String.split_on_char ',' lst)
          |> IntSet.of_list )
    | _ -> assert false
  in
  let graph =
    Graph.update id
      (fun opt ->
        match opt with
        | Some l -> Some (IntSet.add_seq (IntSet.to_seq l) conns)
        | None -> Some conns)
      graph
  in
  IntSet.fold
    (fun elt acc ->
      Graph.update elt
        (fun opt ->
          match opt with
          | Some l -> Some (IntSet.add id l)
          | None -> Some (IntSet.singleton id))
        acc)
    conns graph

let build_graph input =
  let graph = Graph.empty in
  List.fold_left (fun acc x -> parse_line x acc) graph input

let peel graph =
  let outer, inner =
    Graph.partition (fun _ conns -> IntSet.cardinal conns < 4) graph
  in
  let to_remove =
    Graph.fold (fun id _ acc -> IntSet.add id acc) outer IntSet.empty
  in
  Graph.map (fun conns -> IntSet.diff conns to_remove) inner

let find_center graph =
  let rec aux g =
    match
      Graph.filter (fun _ conns -> IntSet.cardinal conns = 4) g |> Graph.to_list
    with
    | [ (id, _) ] -> id
    | _ :: _ -> aux (peel g)
    | [] -> assert false
  in
  aux graph

let solve input = build_graph input |> find_center
let () = Printf.printf "Part 1: %d\n" (solve input)
