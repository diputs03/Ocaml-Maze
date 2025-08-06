open Maze
open Datastruct

module Bfs = struct
  let bfs maze start goal =
    let graph = Maze.to_graph maze in
    let n = Array.length graph in
    let dist = Array.make n (-1) in
    let pred = Array.make n (-1) in
    let q = Queue.create () in
    dist.(start) <- 0;
    Queue.add start q;
    while not (Queue.is_empty q) do
      let u = Queue.pop q in
      List.iter (fun edge ->
        let v = edge.Maze.v in
        if dist.(v) = -1 then (
          dist.(v) <- dist.(u) + 1;
          pred.(v) <- u;
          Queue.add v q
        )
      ) graph.(u)
    done;
    if dist.(goal) = -1 then
      None
    else
      let rec build u acc = 
        if u = -1 then acc 
        else build pred.(u) (u :: acc) 
      in
      Some (dist.(goal), build goal [])
end


module Dijkstra = struct
  module IntPair = struct
    type t = int * int
    let compare (d1, n1) (d2, n2) = 
      match compare d1 d2 with 
      | 0 -> compare n1 n2 
      | c -> c
  end
  module PQ = Treap(IntPair)

  let dijkstra maze start goal =
    let graph = Maze.to_graph maze in
    let n = Array.length graph in
    let dist = Array.make n max_int in
    let pred = Array.make n (-1) in
    dist.(start) <- 0;
    let rec loop pq =
      match PQ.extract_min pq with
      | None -> (dist, pred)
      | Some ((d, u), pq') ->
        if d > dist.(u) then loop pq' else
        let pq'' = List.fold_left (fun acc edge ->
          let v = edge.Maze.v and w = edge.Maze.w in
          let nd = dist.(u) + w in
          if nd < dist.(v) then (
            dist.(v) <- nd;
            pred.(v) <- u;
            PQ.insert acc (nd, v)
          ) else acc
        ) pq' graph.(u) in
        loop pq''
    in
    let (dist, pred) = loop (PQ.insert PQ.empty (0, start)) in
    if pred.(goal) = -1 then
      None
    else
      let rec build u acc = 
        if u = -1 then acc 
        else build pred.(u) (u :: acc) 
      in
      Some (dist.(goal), build goal [])
end

module AStar = struct
  module IntPair = struct
    type t = int * int
    let compare (f1, n1) (f2, n2) = 
      match compare f1 f2 with 
      | 0 -> compare n1 n2 
      | c -> c
  end
  module PQ = Treap(IntPair)

  (* Returns (cost, path) or None *)
  let a_star maze start goal =
    let graph = Maze.to_graph maze in

    let heuristic node goal =
      let cur_coord = Maze.node_coord maze node in
      let nex_coord = Maze.node_coord maze goal in
      List.fold_left2 (fun acc a b -> acc + abs (a - b)) 0 cur_coord nex_coord
    in

    let n = Array.length graph in
    let g_score = Array.make n max_int in
    let pred = Array.make n (-1) in
    g_score.(start) <- 0;
    let rec loop pq =
      match PQ.extract_min pq with
      | None -> None
      | Some ((f, u), pq') ->
        if u = goal then (
          let cost = g_score.(goal) in
          let rec build v acc = 
            if v = -1 then acc 
            else build pred.(v) (v :: acc) 
          in
          Some (cost, build goal [])
        ) else
        let pq'' = List.fold_left (fun acc edge ->
          let v = edge.Maze.v and w = edge.Maze.w in
          let tg = g_score.(u) + w in
          if tg < g_score.(v) then (
            g_score.(v) <- tg;
            pred.(v) <- u;
            let h = heuristic v goal in
            PQ.insert acc (tg + h, v)
          ) else acc
        ) pq' graph.(u) in
        loop pq''
    in
    loop (PQ.insert PQ.empty (heuristic start goal, start))
end

module KthPath = struct
  (* Priority queue element with path tracking *)
  module State = struct
    type t = { node: int; g: int; path: int list }
    let compare a b =
      let fa = a.g in
      let fb = b.g in
      compare fa fb
  end
  module PQ = PersistentLeftistHeap(State)

  let reverse_graph (graph : Maze.edge list array) : Maze.edge list array =
    let n = Array.length graph in
    let rev = Array.make n [] in
    Array.iteri (fun u edges ->
      List.iter (fun { Maze.v; w } ->
        rev.(v) <- { Maze.v = u; w } :: rev.(v)
      ) edges
    ) graph;
    rev

  let reverse_dijkstra graph t =
    let graph_rev = reverse_graph graph in
    let n = Array.length graph_rev in
    let dist = Array.make n max_int in
    let used = Array.make n false in
    let heap = ref (PQ.insert {
      node=t; g=0; path=[t]
      } PQ.empty) in
    dist.(t) <- 0;
    while not (PQ.is_empty !heap) do
      match PQ.extract_min !heap with
      | None -> ()
      | Some (st, heap') ->
        heap := heap';
        let u = st.node and d = st.g in
        if not used.(u) then begin
          used.(u) <- true;
          List.iter (fun { Maze.v; w } ->
            if d + w < dist.(v) then begin
              dist.(v) <- d + w;
              heap := PQ.insert {
                node=v; g=dist.(v); path=[v]
                } !heap
            end
          ) graph_rev.(u)
        end
    done;
    dist

  (* Returns (cost, path) of k-th shortest or None *)
  (* Note that in k is the first parameter to enable polymorphism, used liek k_shortest 1 maze s t*)
  let k_shortest k maze s t =
    let graph = Maze.to_graph maze in
    let graph_rev = reverse_graph graph in
    let h = reverse_dijkstra graph_rev t in
    if h.(s)=max_int then None else
    let cnt = Hashtbl.create 16 in
    let pq = ref PQ.empty in
    pq := PQ.insert { node=s; g=h.(s); path=[s] } !pq;
    let rec loop () =
      match PQ.extract_min !pq with
      | None -> None
      | Some (st, heap') ->
        pq := heap';
        let u = st.node and g = st.g and path = st.path in
        let count_u = (try Hashtbl.find cnt u with _ -> 0) + 1 in
        Hashtbl.replace cnt u count_u;
        if u=t && count_u=k then Some (g, List.rev path)
        else if count_u <= k then begin
          List.iter (fun {Maze.v; w} ->
            if h.(v)<max_int then
              pq := PQ.insert {
                node=v; g=g - h.(u) + w + h.(v); path=v::path
                } !pq
          ) graph.(u);
          loop ()
        end else loop ()
    in loop ()
end