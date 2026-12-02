let program =
  In_channel.with_open_text "../inputs/day2.txt" In_channel.input_all
  |> String.trim

let waypoints = [| 'r'; 'o'; 'y'; 'g'; 'b'; 'v' |]

type state = { position : int; distance : int }

let waypoint_colors = 6
let robot_state = { position = 0; distance = 0 }

let advance state =
  {
    position = (state.position + 1) mod waypoint_colors;
    distance = state.distance + 1;
  }

let solve program =
  let rec find_waypoint state wp =
    let next = advance state in
    if waypoints.(next.position) = wp then next else find_waypoint next wp
  in
  let final_state = String.fold_left find_waypoint robot_state program in
  final_state.distance

let () = Printf.printf "Part 1: %d\n" (solve program)

(* NOTE(emi): build a map with available waypoints and then consume them to get the largest distance possible? *)
let parse_program program =
  let available_wps = Hashtbl.create waypoint_colors in
  let increment color =
    let new_val =
      Option.fold ~none:1 ~some:(( + ) 1) (Hashtbl.find_opt available_wps color)
    in
    Hashtbl.replace available_wps color new_val
  in
  let () = String.iter increment program in
  available_wps

let rebuild_program table program =
  let get_next_farthest_color color =
    match color with
    | 'r' -> 'v'
    | 'o' -> 'r'
    | 'y' -> 'o'
    | 'g' -> 'y'
    | 'b' -> 'g'
    | 'v' -> 'b'
    | _ -> assert false
  in
  let rec get_farthest_available_color color =
    match Hashtbl.find_opt table color with
    | Some count ->
        if count > 0 then Some color
        else get_farthest_available_color (get_next_farthest_color color)
    | None when Hashtbl.length table > 0 ->
        get_farthest_available_color (get_next_farthest_color color)
    | None -> None
  in
  let reduce_color_available color =
    match Hashtbl.find_opt table color with
    | Some count when count = 1 -> Hashtbl.remove table color
    | Some count when count > 1 -> Hashtbl.replace table color (count - 1)
    | _ -> assert false
  in
  let pick_color new_program color =
    match get_farthest_available_color color with
    | Some new_color ->
        reduce_color_available new_color;
        (new_color, new_color :: new_program)
    | None -> (' ', new_program)
  in
  let _, new_program =
    String.fold_left
      (fun (cur_color, new_program) _ -> pick_color new_program cur_color)
      ('r', []) program
  in
  List.to_seq (List.rev new_program) |> String.of_seq

let () =
  let rebuilt_program = rebuild_program (parse_program program) program in
  let solved = solve rebuilt_program in
  Printf.printf "Part 2: %d\n" solved
