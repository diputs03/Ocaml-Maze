open Maze
open Generator
open Solver
open Evaluator

let test1 () =
  let tests = [
    [10; 10]; [50; 50]; [100; 100];
    [10; 10; 10];
    [10; 10; 10; 10];
  ] in

  Eval_sol.efficiency_test_init Generate_Rand.generate tests "Generated_Rand";

  let oc = open_in "Generated_Rand" in

  let mazes = ref [] in

  Printf.printf "Using data from Generated_Rand\n";
  let rec read_lines () =
    try
      let maze = Maze.parse_string (input_line oc) in
      let cnt = Array.fold_left ( * ) 1 maze.Maze.dims in
      mazes := (maze, 0, cnt - 1) :: !mazes;
      read_lines ()
    with
    | End_of_file -> close_in oc;
  in
  read_lines ();
  mazes := List.rev !mazes;

  Eval_sol.efficiency_test "A*" AStar.a_star !mazes 10


let test2 () =
  let tests = [
    [10; 10]; [50; 50]; [100; 100];
    [10; 10; 10];
    [10; 10; 10; 10];
  ] in

  Eval_sol.efficiency_test_init Generate_Dfs.generate tests "Generated_Dfs"


let test3 () =
  let oc = open_in "Generated_Dfs" in
  let maze = Maze.parse_string (input_line oc) in
  close_in oc;

  let dims = maze.Maze.dims in
  let src = 0 in
  let dst = Array.fold_left ( * ) 1 dims - 1 in

  let name = "A*" in
  let solver = AStar.a_star in

  let print_path path =
    let coord_strings = List.map (fun idx ->
      let coords = Maze.node_coord maze idx in
      let inside = String.concat "," (List.map string_of_int coords) in
      "(" ^ inside ^ ")"
    ) path in
    print_endline (String.concat " -> " coord_strings)
  in

  let (res_opt, t) = Eval_sol.time (fun () -> solver maze src dst) () in
  match res_opt with
  | None ->
      Printf.printf "%s:\n  No path found\n  Time = %.6fs\n\n" name t
  | Some (cost, path) ->
      Printf.printf "%s:\n  Length = %d\n  Cost = %d\n  Time = %.6fs\n\n"
        name (List.length path) cost t;
      print_path path

let () =
  (* test1 (); *)
  test2 ();
  test3 ();
