open Maze
open Solver
open Generator

module Eval_gen = struct
  (* Use Dijkstra to compute shortest path length from start to goal *)
  let path_length maze start goal =
    let open Solver in
    let opt = Dijkstra.dijkstra maze start goal in
    match opt with
    | None -> -1
    | Some (dist, path) -> dist

  (* Count junctions (branching degree ≥ 3) *)
  let junctions maze =
    let graph = Maze.to_graph maze in
    Array.fold_left (fun acc edges ->
      if List.length edges >= 3 then acc + 1 else acc
    ) 0 graph

  (* Count dead ends (branching degree = 1) *)
  let dead_ends maze =
    let graph = Maze.to_graph maze in
    Array.fold_left (fun acc edges ->
      if List.length edges = 1 then acc + 1 else acc
    ) 0 graph

  (* Compute average branching factor *)
  let average_branching maze =
    let graph = Maze.to_graph maze in
    let total = Array.fold_left (fun acc edges -> acc + List.length edges) 0 graph in
    float_of_int total /. float_of_int (Array.length graph)

  (* Compute graph density = actual / max possible edges *)
  let density maze =
    let graph = Maze.to_graph maze in
    let n = Array.length graph in
    let total_edges = Array.fold_left (fun acc edges -> acc + List.length edges) 0 graph / 2 in
    let max_possible = n * (n - 1) / 2 in
    if max_possible = 0 then 0.0
    else float_of_int total_edges /. float_of_int max_possible

  (* Loop factor = total edges - (n - 1), which is 0 for trees *)
  let loop_factor maze =
    let graph = Maze.to_graph maze in
    let n = Array.length graph in
    let total_edges = Array.fold_left (fun acc edges -> acc + List.length edges) 0 graph / 2 in
    total_edges - (n - 1)

  let time f x =
    let t1 = Sys.time () in
    let r = f x in
    let t2 = Sys.time () in
    (r, t2 -. t1)

  let drive_one name generator dim dims =
    let (maze, t) = time (fun () -> generator dim dims) () in
    let start = 0 in
    let goal = (List.fold_left ( * ) 1 dims) - 1 in

    Printf.printf "%s: used %f s for generation\n" name t;
    Printf.printf "minimum path length: %d\n"      (path_length       maze start goal);
    Printf.printf "number of junctions: %d\n"      (junctions         maze);
    Printf.printf "number of dead ends: %d\n"      (dead_ends         maze);
    Printf.printf "calc average branching: %f\n"   (average_branching maze);
    Printf.printf "calc graph density: %f\n"       (density           maze);
    Printf.printf "calc loop factor: %d\n"         (loop_factor       maze);
    Printf.printf "\n"
  
  let test_all dims = 
    Printf.printf "Generating maze of dimensions: [%s]\n"
      (String.concat "; " (List.map string_of_int dims));
    let dim = List.length dims in
    Printf.printf "\n";
    
    drive_one "Dfs"    Generate_Dfs.generate   dim dims;
    drive_one "AStar"  Generate_Astar.generate dim dims;
    drive_one "Random" Generate_Rand.generate  dim dims

  let efficiency_test name generator tests base =
    Printf.printf "Stats for %s:\n" name;

    List.iter (fun dims ->
      let tot = ref 0. in
      let cnt = ref 0 in
      for it = 0 to base - 1 do
        let (_maze, t) = time (fun () -> generator (List.length dims) dims) () in
        tot := !tot +. t;
        cnt := !cnt + 1;
      done;
      let avg = !tot /. float_of_int !cnt in
      print_string "[";
      let rec aux = function
        | [] -> ()
        | [x] -> print_int x
        | x :: xs -> print_int x; print_string "; "; aux xs
      in
      aux dims;
      print_string "]\n";

      Printf.printf "Average generation time: %f seconds over %d runs\n" avg !cnt;
    ) tests;


end

module Eval_sol = struct
  let time f x =
    let start = Sys.time () in
    let result = f x in
    let finish = Sys.time () in
    (result, finish -. start)

  (* Print a path nicely *)
  let print_path path =
    let s = String.concat " -> " (List.map string_of_int path) in
    Printf.printf "[%s]\n" s

  let drive_one name solver maze src dst = 
    let (res_opt, t) = time (fun () -> solver maze src dst) () in
    match res_opt with
    | None ->
        Printf.printf "%s:\n  No path found\n  Time = %.6fs\n\n" name t
    | Some (cost, path) ->
        Printf.printf "%s:\n  Length = %d\n  Cost = %d\n  Time = %.6fs\n\n"
          name (List.length path) cost t

  let test_all maze src dst =
    Printf.printf "Source: %d\nDestination: %d\n\n" src dst;

    let k = 3 in

    drive_one "Bfs"                                                  Bfs.bfs              maze src dst;
    drive_one "Dijkstra"                                             Dijkstra.dijkstra    maze src dst;
    drive_one "A*"                                                   AStar.a_star         maze src dst;
    drive_one (String.concat " " [string_of_int k; "shortest path"]) (KthPath.k_shortest k) maze src dst

  let efficiency_test_init generator tests filename = 
    let oc = open_out filename in
    List.iter(fun dims ->
      Printf.fprintf oc "%s\n" (Maze.to_string (generator (List.length dims) dims));
      ) tests;
    close_out oc

  let efficiency_test name solver tests base = 
    Printf.printf "Stats for %s:\n" name;

    List.iter (fun test ->
      let (maze, src, dst) = test in
      let tot = ref 0. in
      let cnt = ref 0 in
      for it = 0 to base - 1 do
        let (res_opt, t) = time (fun () -> solver maze src dst) () in
        tot := !tot +. t;
        cnt := !cnt + 1;
      done;
      let avg = !tot /. float_of_int !cnt in
      print_string "[";
      Array.iteri (fun i x ->
        if i > 0 then print_string "; ";
        print_int x
      ) maze.Maze.dims;
      print_string "]\n";

      Printf.printf "Average solving time: %f seconds over %d runs\n" avg !cnt;
    ) tests;
end