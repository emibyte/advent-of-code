let program =
  In_channel.with_open_text "../inputs/day2.txt" In_channel.input_all
  |> String.trim

let waypoints = [| 'r'; 'o'; 'y'; 'g'; 'b'; 'v' |]

type state = { position : int; distance : int }

let loop_count = 6
let robot_state = { position = 0; distance = 0 }

let advance state =
  {
    position = (state.position + 1) mod loop_count;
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
