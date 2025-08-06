module Maze = struct
  type t = {
    dim : int;
    dims : int array;
    core : bool array array;
  }

  type edge = {
    v : int;
    w : int;
  }

  let prod dims =
    Array.fold_left ( * ) 1 dims

  let init dim dims_list =
    let dims = Array.of_list dims_list in
    let total = prod dims in
    let core = Array.init dim (fun i ->
      if dims.(i) <= 1 then [||]
      else 
        let count = total / dims.(i) * (dims.(i) - 1) in
        Array.make count false
    ) in
    { dim; dims; core }

  let set_all_walls maze value =
    { maze with core = Array.map (
        Array.map (fun _ -> value)
        ) maze.core }

  let node_coord maze idx0 = 
    let idx = ref idx0 in
    let res = Array.make maze.dim 0 in
    for i = maze.dim - 1 downto 0 do
      res.(i) <- !idx mod maze.dims.(i);
      idx := !idx / maze.dims.(i)
    done;
    Array.to_list res


  let wall_coord maze dir idx0 =
    let idx = ref idx0 in
    let res = Array.make maze.dim 0 in
    for i = maze.dim - 1 downto 0 do
      if i = dir then (
        res.(i) <- !idx mod (maze.dims.(i) - 1);
        idx := !idx / (maze.dims.(i) - 1)
      ) else (
        res.(i) <- !idx mod maze.dims.(i);
        idx := !idx / maze.dims.(i)
      )
    done;
    Array.to_list res

  let node_index maze coords =
    let idx = ref 0 in
    let mul = ref 1 in
    for i = maze.dim - 1 downto 0 do
      idx := !idx + coords.(i) * !mul;
      mul := !mul * maze.dims.(i)
    done;
    !idx

  let wall_index maze dir coords =
    let idx = ref 0 in
    let mul = ref 1 in
    for i = maze.dim - 1 downto 0 do
      if i = dir then (
        idx := !idx + coords.(i) * !mul;
        mul := !mul * (maze.dims.(i) - 1)
      ) else (
        idx := !idx + coords.(i) * !mul;
        mul := !mul * maze.dims.(i)
      )
    done;
    !idx

  let to_graph maze =
    let n_nodes = prod maze.dims in
    let g = Array.make n_nodes [] in
    for dir = 0 to maze.dim - 1 do
      if maze.dims.(dir) > 1 then
        for j = 0 to Array.length maze.core.(dir) - 1 do
          if not maze.core.(dir).(j) then
            let coords = 
              wall_coord maze dir j |> Array.of_list 
            in
            let node1 = node_index maze coords in
            let coords2 = Array.copy coords in
            coords2.(dir) <- coords.(dir) + 1;
            if coords2.(dir) < maze.dims.(dir) then (
              let node2 = node_index maze coords2 in
              g.(node1) <- {v = node2; w = 1} :: g.(node1);
              g.(node2) <- {v = node1; w = 1} :: g.(node2);
            )
        done
    done;
    g

  let print_2d maze =
    if maze.dim <> 2 then failwith "Not a 2D maze";
    let rows = maze.dims.(0) in
    let cols = maze.dims.(1) in
    
    (* Top border *)
    for _ = 0 to cols - 1 do print_string "+---" done;
    print_endline "+";
    
    for i = 0 to rows - 1 do
      (* Print west wall and cell content *)
      print_string "|";
      for j = 0 to cols - 1 do
        print_string "   ";
        if j < cols - 1 then
          let idx = wall_index maze 1 [| i; j |] in
          print_string (if maze.core.(1).(idx) then "|" else " ")
      done;
      print_endline "|";
      
      (* Print south walls if not last row *)
      if i < rows - 1 then (
        for j = 0 to cols - 1 do
          print_string "+";
          let idx = wall_index maze 0 [| i; j |] in
          print_string (if maze.core.(0).(idx) then "---" else "   ")
        done;
        print_endline "+"
      )
    done;
    
    (* Bottom border *)
    for _ = 0 to cols - 1 do print_string "+---" done;
    print_endline "+"

  let print_flat maze dim1 dim2 =
    let dim = maze.dim in
    if dim1 = dim2 || dim1 >= dim || dim2 >= dim || dim < 2 then
      failwith "Invalid dimensions";

    let fixed = Array.make dim 0 in

    (* List of all dimensions not dim1 or dim2 *)
    let perp_dims =
      List.init dim Fun.id
      |> List.filter (fun d -> d <> dim1 && d <> dim2)
      |> Array.of_list
    in

    (* Recursive function to fix perpendicular dimensions *)
    let rec fix_dims i =
      if i = Array.length perp_dims then
        (* All perpendiculars fixed, now print a 2D slice *)
        let size1 = maze.dims.(dim1) in
        let size2 = maze.dims.(dim2) in

        (* Print header *)
        Printf.printf "\nSlice at ";
        Array.iteri (fun d v ->
          if d <> dim1 && d <> dim2 then
            Printf.printf "dim%d=%d " d v
        ) fixed;
        print_newline ();

        (* Print top border *)
        for _ = 0 to size2 - 1 do print_string "+---" done;
        print_endline "+";

        for i1 = 0 to size1 - 1 do
          (* Print west wall and content *)
          print_string "|";
          for i2 = 0 to size2 - 1 do
            fixed.(dim1) <- i1;
            fixed.(dim2) <- i2;
            print_string "   ";
            if i2 < size2 - 1 then (
              let idx = wall_index maze dim2 fixed in
              print_string (if maze.core.(dim2).(idx) then "|" else " ")
            )
          done;
          print_endline "|";

          (* Print south walls *)
          if i1 < size1 - 1 then (
            for i2 = 0 to size2 - 1 do
              fixed.(dim1) <- i1;
              fixed.(dim2) <- i2;
              print_string "+";
              let idx = wall_index maze dim1 fixed in
              print_string (if maze.core.(dim1).(idx) then "---" else "   ")
            done;
            print_endline "+"
          )
        done;

        (* Bottom border *)
        for _ = 0 to size2 - 1 do print_string "+---" done;
        print_endline "+"

      else
        (* Recurse on next perpendicular dimension *)
        let d = perp_dims.(i) in
        for v = 0 to maze.dims.(d) - 1 do
          fixed.(d) <- v;
          fix_dims (i + 1)
        done
    in

    fix_dims 0

  let to_string maze =
    let so_arr f arr =
      "[" ^ String.concat "; " (Array.to_list (Array.map f arr)) ^ "]"
    in
    let so_bool b =
      if b then "1" else "0"
    in
    let so_matrix m =
      so_arr (so_arr so_bool) m
    in
    let dim_s  = string_of_int maze.dim in
    let dims_s = so_arr string_of_int maze.dims in
    let core_s = so_matrix maze.core in
    Printf.sprintf
      "Maze { dim = %s; dims = %s; core = %s }"
      dim_s dims_s core_s


  let parse_string str =
    (* Extract the content inside the curly braces *)
    let extract_braced_content s =
      let start = String.index s '{' + 1 in
      let end_ = String.rindex s '}' in
      String.sub s start (end_ - start) |> String.trim
    in

    let split_top_level_fields s =
      let len = String.length s in
      let rec aux i acc depth last =
        if i = len then
          List.rev (String.sub s last (i - last) :: acc)
        else
          match s.[i] with
          | '[' -> aux (i+1) acc (depth+1) last
          | ']' -> aux (i+1) acc (depth-1) last
          | ';' when depth = 0 -> aux (i+1) (String.sub s last (i - last) :: acc) depth (i+1)
          | _ -> aux (i+1) acc depth last
      in
      aux 0 [] 0 0 |> List.map String.trim
    in

    let parse_array f s =
      let inner = String.sub s 1 (String.length s - 2) in
      if inner = "" then [||]
      else
        inner
        |> String.split_on_char ';'
        |> List.map String.trim
        |> Array.of_list
        |> Array.map f
    in

    let parse_bool_matrix s =
      (* Helper function to parse a single array string *)
      let parse_bool_array arr_str =
        let arr_str = String.trim arr_str in
        if arr_str = "[]" then [||]
        else if arr_str.[0] = '[' && arr_str.[String.length arr_str - 1] = ']' then
          let inner = String.sub arr_str 1 (String.length arr_str - 2) in
          String.split_on_char ';' inner
          |> List.map String.trim
          |> List.map (fun s -> s = "1" || s = "true")
          |> Array.of_list
        else
          failwith ("Malformed array: " ^ arr_str)
      in

      (* Split the matrix string into individual array strings *)
      let split_arrays s =
        let len = String.length s in
        let rec aux i acc =
          if i >= len then List.rev acc
          else if s.[i] = '[' then
            let start = i in
            let depth = ref 1 in
            let j = ref (i + 1) in
            while !j < len && !depth > 0 do
              (match s.[!j] with
              | '[' -> incr depth
              | ']' -> decr depth
              | _ -> ());
              incr j
            done;
            let arr_str = String.sub s start (!j - start) in
            (* skip any semicolons or whitespace after the array *)
            let rec skip_separators k =
              if k < len && (s.[k] = ';' || Char.code s.[k] <= 32) then skip_separators (k + 1)
              else k
            in
            aux (skip_separators !j) (arr_str :: acc)
          else
            failwith ("Unexpected character in core matrix: " ^ Char.escaped s.[i])
        in
        aux 0 []
      in

      let s_trimmed = String.trim s in
      if s_trimmed = "[]" then [||]
      else if s_trimmed.[0] = '[' && s_trimmed.[String.length s_trimmed - 1] = ']' then
        let inner = String.sub s_trimmed 1 (String.length s_trimmed - 2) in
        split_arrays inner
        |> List.map parse_bool_array
        |> Array.of_list
      else
        failwith ("Malformed matrix: " ^ s)
      in
    

    let content = extract_braced_content str in
    let fields = split_top_level_fields content in
    let field_map =
      fields
      |> List.map (fun field ->
          match String.split_on_char '=' field with
          | [k; v] -> (String.trim k, String.trim v)
          | _ -> failwith ("Bad field: " ^ field))
      |> List.to_seq |> Hashtbl.of_seq
    in
    let dim = int_of_string (Hashtbl.find field_map "dim") in
    let dims = parse_array int_of_string (Hashtbl.find field_map "dims") in
    let core = parse_bool_matrix (Hashtbl.find field_map "core") in
    { dim; dims; core }

  let print_path path =
    let coord_strings = List.map (fun idx ->
      let coords = Maze.node_coord maze idx in
      let inside = String.concat "," (List.map string_of_int coords) in
      "(" ^ inside ^ ")"
    ) path in
    print_endline (String.concat " -> " coord_strings)

end
