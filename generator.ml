open Maze
open Datastruct

module Generate_Dfs = struct
(* Shuffle a list using Fisher-Yates algorithm *)
  let shuffle_list list =
    let arr = Array.of_list list in
    for i = Array.length arr - 1 downto 1 do
      let j = Random.int (i + 1) in
      let tmp = arr.(i) in
      arr.(i) <- arr.(j);
      arr.(j) <- tmp
    done;
    Array.to_list arr

  let get_unvisited_neighbors (maze: Maze.t) visited coords =
    let neighbors = ref [] in
    for d = 0 to maze.dim - 1 do
      for sign = -1 to 1 do
        if sign <> 0 then (
          let new_coords = Array.copy coords in
          new_coords.(d) <- coords.(d) + sign;
          
          (* Check bounds *)
          if new_coords.(d) >= 0 && new_coords.(d) < maze.dims.(d) then (
            let node_idx = Maze.node_index maze new_coords in
            if not visited.(node_idx) then (
              neighbors := (d, sign, new_coords) :: !neighbors
            )
          )
        )
      done
    done;
    shuffle_list !neighbors

  let generate dim dims_list =
    (* First create the basic maze structure *)
    let maze = Maze.init dim dims_list in
    (* Then initialize all walls to true *)
    let maze = { maze with core = 
                 Array.init dim (fun d -> 
                   if maze.dims.(d) <= 1 then [||]
                   else Array.make (Array.length maze.core.(d)) true
                 )
               } in
    
    let dims = Array.of_list dims_list in
    let total_cells = Maze.prod dims in
    let visited = Array.make total_cells false in
    let stack = Stack.create () in
    
    (* Start at origin (0,0,...,0) *)
    let start_coords = Array.make dim 0 in
    visited.(Maze.node_index maze start_coords) <- true;
    Stack.push start_coords stack;
    
    while not (Stack.is_empty stack) do
      let coords = Stack.pop stack in
      let neighbors = get_unvisited_neighbors maze visited coords in
      
      if neighbors <> [] then (
        Stack.push coords stack;
        
        let (d, sign, new_coords) = 
          List.nth neighbors (Random.int (List.length neighbors)) in
        
        (* Calculate proper wall position *)
        let wall_coords = 
          if sign > 0 then Array.copy coords  (* Positive direction *)
          else Array.copy new_coords          (* Negative direction *)
        in
        
        (* Remove wall between current and neighbor *)
        let wall_idx = Maze.wall_index maze d wall_coords in
        maze.core.(d).(wall_idx) <- false;
        
        (* Mark neighbor as visited *)
        let node_idx = Maze.node_index maze new_coords in
        visited.(node_idx) <- true;
        Stack.push new_coords stack
      )
    done;
    maze
  end

module Generate_Astar = struct
  module AStarNode = struct
    type t = {
      coords : int array;
      g : float;  (* Distance from start *)
      h : float;  (* Distance to target *)
      r : float;  (* Randomness factor *)
    }
    
    let compare a b =
      compare (0. -. a.g -. 0.01 *. a.h -. a.r +. 114514.) (0. -. b.g -. 0.01 *. b.h -. b.r +. 114514.)
  end

  module PQ = Treap(AStarNode)

  let generate dim dims_list =
    let randomness = 0.5 in
    let maze = 
      let m = Maze.init dim dims_list in
      { m with core = Array.map (Array.map (fun _ -> true)) m.core }
    in
    let dims = Array.of_list dims_list in
    
    (* Choose random start and target positions *)
    let start = Array.init dim (fun i -> Random.int dims.(i)) in
    let target = Array.init dim (fun i -> Random.int dims.(i)) in
    
    let heuristic a b =
      let acc = ref 0 in
      for i = 0 to Array.length a - 1 do
        acc := !acc + abs (a.(i) - b.(i))
      done;
      float_of_int !acc
    in

    let visited = Array.make (Maze.prod dims) false in
    let pq = ref PQ.empty in
    
    (* Add start node *)
    pq := PQ.insert !pq {
      coords = start;
      g = 0.;
      h = heuristic start target;
      r = Random.float randomness;
    };
    visited.(Maze.node_index maze start) <- true;
    
    while not (PQ.is_empty !pq) do
      match PQ.extract_min !pq with
      | None -> ()
      | Some (current, pq') ->
          pq := pq';
          
          (* Explore all dimensions *)
          for d = 0 to dim - 1 do
            (* Try both directions *)
            for sign = -1 to 1 do
              if sign <> 0 then (
                let neighbor = Array.copy current.coords in
                neighbor.(d) <- current.coords.(d) + sign;
                
                (* Check bounds *)
                if neighbor.(d) >= 0 && neighbor.(d) < dims.(d) then (
                  let idx = Maze.node_index maze neighbor in
                  if not visited.(idx) then (
                    (* Remove wall between current and neighbor *)
                    let wall_coords = 
                      if sign > 0 then current.coords else neighbor in
                    let wall_idx = Maze.wall_index maze d wall_coords in
                    maze.core.(d).(wall_idx) <- false;
                    
                    (* Mark as visited and add to queue *)
                    visited.(idx) <- true;
                    pq := PQ.insert !pq {
                      coords = neighbor;
                      g = current.g +. 1.;
                      h = heuristic current.coords neighbor;
                      r = Random.float randomness;
                    }
                  )
                )
              )
            done
          done
    done;
    maze
end

module Generate_Rand = struct
  open Maze

  let generate dim dims =
    let arr_dims = Array.of_list dims in
    let total_cells = Maze.prod arr_dims in
    let directions = 2 * dim in
    let core = Array.init directions (fun _ ->
      Array.init total_cells (fun _ ->
        Random.bool ()
      )
    ) in
    { dim; dims = arr_dims; core }
end
