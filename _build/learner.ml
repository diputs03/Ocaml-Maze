(* RNN-based path prediction module for Maze navigation *)

open Owl
open Owl.Dense.Ndarray.S
open Owl_neural_graph  (* hypothetical graph-RNN extensions *)

module RNNPredictor = struct
  (* Model configuration *)
  type config = {
    hidden_size : int;
    input_size  : int;
    output_size : int;
    seq_len     : int;
    batch_size  : int;
    learning_rate : float;
  }

  (* RNN model container *)
  type model = {
    config : config;
    rnn : Owl.Neural.Graph.t;
    params : Params.param array;
  }

  (* Initialize an RNN model given maze dimensions *)
  let init_model ~config =
    (* Build a computation graph: Input -> RNN cells -> Dense output *)
    let g = Neural.Graph.input [| config.seq_len; config.input_size; config.batch_size |] in
    let rnn_out = Neural.Graph.(g
      |> input_node "x"
      |> rnn ~kind:`LSTM ~hidden:config.hidden_size ~layers:1)
    in
    let logits = Neural.Graph.(rnn_out |> dense config.output_size ~act_typ:Activation.(Softmax)) in
    let params = Params.of_network logits in
    { config; rnn = logits; params }

  (* Convert maze and start/dst to training sample sequence *)
  let maze_to_sequence maze src dst seq_len =
    (* TODO: extract node coordinates and adjacency, encode as one-hot or embedding *)
    let nodes = Maze.prod maze.Maze.dims in
    let feats = Mat.zeros seq_len nodes in
    (* placeholder: mark src at t=0, dst at last step *)
    Mat.set feats [ [0; src] ] 1.;
    Mat.set feats [ [seq_len - 1; dst] ] 1.;
    feats

  (* Training loop over examples *)
  let train model mazes paths ~epochs =
    let opt = Optimiser.adam ~learning_rate:model.config.learning_rate model.params in
    for epoch = 1 to epochs do
      Array.iteri (fun i (maze, src, dst) ->
        (* Prepare input/output sequence *)
        let x = maze_to_sequence maze src dst model.config.seq_len in
        let y = maze_to_sequence maze src dst model.config.seq_len in
        let loss = Neural.Graph.train ~optim:opt model.rnn x y in
        if i mod 50 = 0 then
          Printf.printf "Epoch %d, example %d, loss=%f\n" epoch i loss
      ) mazes;
    done

  (* Predict path: returns list of node indices *)
  let predict model maze src dst =
    let x = maze_to_sequence maze src dst model.config.seq_len in
    let y_pred = Neural.Graph.run model.rnn x in
    (* Extract most probable node at each time step *)
    Array.init model.config.seq_len (fun t ->
      let slice = Mat.get_slice [[t]; []; []] y_pred in
      let _, idx = Mat.max_i slice in
      idx
    )
end
