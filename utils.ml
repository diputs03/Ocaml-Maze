open Maze

let efficiency_test_init generator tests filename = 
  let oc = open_out filename in
  List.iter(fun dims ->
    Printf.fprintf oc "%s\n" (Maze.to_string (generator (List.length dims) dims));
    ) tests;
  close_out oc