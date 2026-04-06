open Core
open Hardcaml
module Clocking = Clocking
module Cycle = Int

module Start_and_end_cycles = struct
  type t =
    { start_cycle : Cycle.t
    ; end_cycle : Cycle.t
    }
  [@@deriving sexp_of, fields ~getters]

  module Option = struct
    type nonrec t = t option

    let to_string = function
      | None -> "No start/end"
      | Some { start_cycle; end_cycle } ->
        [%string "(start, end)=(%{start_cycle#Int}, %{end_cycle#Int})"]
    ;;
  end
end

(* Internal metadata that we track per node *)
module Node_metadata = struct
  type t =
    { endpoints : Start_and_end_cycles.t option
    ; input_precisions : Precision.t list
    ; output_precision : Precision.t
    ; mutable output : Signal.t Function.Output.t option
    (* This should only be [None] when the graph is initially constructed; not during the
       [wire_up] phase. *)
    }
  [@@deriving fields ~getters]
end

module By_node = struct
  type 'a t = 'a Int.Table.t

  let get_node t node = Hashtbl.find_exn t (Node.id node)
  let set_node t node data = Hashtbl.set t ~key:(Node.id node) ~data
end

type t =
  { outputs : Node.t list
  ; latency : int
  ; internal_by_node : Node_metadata.t By_node.t
  }

let all_parents_are_constant ~node =
  let parents = Node.parents node in
  (not (List.is_empty parents)) && List.for_all parents ~f:Node.is_constant
;;

let construct_internal_of_node ~internal_by_node ~node =
  let parent_internals =
    Node.parents node (* Find the end cycles of all the parents *)
    |> List.map ~f:(By_node.get_node internal_by_node)
  in
  let endpoints =
    if all_parents_are_constant ~node
    then
      (* If all the parents are constant, this node is also treated as a constant. *)
      None
    else (
      let start_cycle =
        parent_internals (* Find the end cycles of all the parents *)
        (* Filter out any parents with [end_cycle = None] - this means they are always
           valid. *)
        |> List.filter_map ~f:Node_metadata.endpoints
        (* Find the parent with the latest [end_cycle]. *)
        |> List.map ~f:Start_and_end_cycles.end_cycle
        |> List.max_elt ~compare:Int.compare
        (* If there are no parents, then the start cycle is 0. *)
        |> Option.value ~default:0
      in
      match Node.latency node with
      | None -> None
      | Some v -> Some { Start_and_end_cycles.start_cycle; end_cycle = start_cycle + v })
  in
  let input_precisions = parent_internals |> List.map ~f:Node_metadata.output_precision in
  let output_precision =
    match node with
    | Input { precision; _ } | Constant { precision; _ } -> precision
    | Function { metadata = { infer_output_precision; _ }; _ } ->
      infer_output_precision input_precisions
  in
  { Node_metadata.endpoints; output = None; input_precisions; output_precision }
;;

let get_node_metadata ~internal_by_node ~node = By_node.get_node internal_by_node node

let latency_of_node ~(internal_by_node : Node_metadata.t By_node.t) ~node =
  Option.map
    (get_node_metadata ~internal_by_node ~node).endpoints
    ~f:(fun { end_cycle; _ } -> end_cycle)
;;

(* Construct a graph from the given output nodes, annotating all of the relevant
   information. The final output will be fixed latency, and correspond to the latency of
   the slowest output - the remaining outputs get pipelined to that latency. *)
let of_output_nodes outputs =
  let internal_by_node = Int.Table.create () in
  let construct_node node =
    (* Construct the internal data for this node. *)
    let internal = construct_internal_of_node ~internal_by_node ~node in
    By_node.set_node internal_by_node node internal
  in
  (* Do the initial traversal of the entire graph, discovered from all output nodes. *)
  Node.postorder_traversal outputs ~f:construct_node;
  (* Compute the total output latency. *)
  let latency =
    List.fold ~init:None outputs ~f:(fun acc node ->
      let node_latency = latency_of_node ~internal_by_node ~node in
      match acc, node_latency with
      | None, None -> None
      | None, Some latency -> Some latency
      | Some acc, None -> Some acc
      | Some acc, Some latency -> Some (Int.max acc latency))
  in
  if Option.is_none latency
  then
    raise_s
      [%message "At least one output in the computation graph must be non-constant!"];
  let latency = Option.value_exn latency in
  (* Construct pipelining for the output nodes that need it and traverse these nodes. *)
  let aligned_outputs =
    List.map outputs ~f:(fun node ->
      match latency_of_node ~internal_by_node ~node with
      | None -> (* The output is a constant; doesn't require any pipelining. *) node
      | Some node_latency ->
        let needed_pipelining = latency - node_latency in
        assert (needed_pipelining >= 0);
        if needed_pipelining = 0
        then node
        else (
          let pipelined_node =
            Node.generic_function
              ~metadata:
                { tag = "output_pipeline"
                ; latency = needed_pipelining
                ; infer_output_precision =
                    (function
                      | [ a ] -> a
                      | _ -> assert false)
                ; create =
                    (fun _scope
                      ~clocking
                      ~build_mode:_
                      ~input_precisions:_
                      (inputs : Function.Input.t) ->
                      { Function.Output.overflow = Signal.gnd
                      ; q =
                          List.hd_exn inputs
                          |> Clocking.pipeline clocking ~n:needed_pipelining
                      })
                ; propagate_input_overflows = None
                }
              ~shared:false
              [ node ]
          in
          construct_node pipelined_node;
          pipelined_node))
  in
  { outputs = aligned_outputs; latency; internal_by_node }
;;

let latency { latency; _ } = latency

let get_node_metadata { internal_by_node; _ } node =
  get_node_metadata ~internal_by_node ~node
;;

module Harden = struct
  module Function_usage_by_cycle = struct
    type t = Function.IO.t list Cycle.Table.t Function.Tag.Table.t
  end

  (* Construct a wire for a given node. *)
  let wire t (node : Node.t) =
    match node with
    | Input _ | Constant _ ->
      raise_s
        [%message
          "Shouldn't be called on inputs/constants; they already have their output \
           values given."]
    | Function _ ->
      let%tydi { output_precision; _ } = get_node_metadata t node in
      Hardcaml.Signal.wire (Precision.width output_precision)
  ;;

  (* Construct and save the output wires for each node in the graph. *)
  let construct_wires scope ~input_signal_by_node t =
    let input_signal_by_id =
      List.map input_signal_by_node ~f:(fun (node, s) -> Node.id node, s)
      |> Int.Table.of_alist_exn
    in
    Node.postorder_traversal t.outputs ~f:(fun node ->
      let internal = get_node_metadata t node in
      let q =
        match node with
        | Input { id; precision; label = _; latency = _ }
        | Constant { id; precision; value = None; label = _ } ->
          (match Hashtbl.find input_signal_by_id id with
           | None ->
             raise_s
               [%message
                 "[Input]/[Constant] node wasn't specified in [input_signal_by_node]"
                   (node : Node.t)]
           | Some signal ->
             if Signal.width signal <> Precision.width precision
             then
               raise_s
                 [%message
                   "[construct_wires] width of signal doesn't match precision"
                     (node : Node.t)
                     (Signal.width signal : int)
                     (precision : Precision.t)];
             signal)
        | Constant { precision; value = Some value; label; id = _ } ->
          let width = Precision.width precision in
          if width <= 0
          then
            raise_s
              [%message
                "Constant width must be positive!"
                  (precision : Precision.t)
                  (value : int)
                  (label : string)];
          Signal.of_int_trunc value ~width:(Precision.width precision)
        | Function _ as node -> wire t node
      in
      let overflow =
        match node with
        | Input _ | Constant _ -> Signal.zero 1
        | Function _ -> Signal.wire 1
      in
      let output =
        Function.Output.Of_signal.apply_names
          ~prefix:[%string "%{(Node.label node)}$output$"]
          ~naming_op:(Scope.naming scope)
          { q; overflow }
      in
      internal.output <- Some output)
  ;;

  let rec pipeline_with_name scope ~name ?(attributes = []) clocking ~n ?enable d =
    let ( -- ) = Scope.naming scope in
    let maybe_add_attributes s = List.fold attributes ~init:s ~f:Signal.add_attribute in
    if n = 0
    then d
    else
      maybe_add_attributes
        (Clocking.reg
           clocking
           ?enable
           (pipeline_with_name scope ~name ~attributes clocking ~n:(n - 1) ?enable d))
      -- [%string "%{name}_pipeline_%{n#Int}"]
  ;;

  let pipeline_output_with_name scope ~name ?attributes ?enable ~n clocking t =
    Function.Output.map2 Function.Output.port_names t ~f:(fun port_name d ->
      pipeline_with_name
        scope
        ~name:(name ^ "$" ^ port_name)
        ?attributes
        clocking
        ~n
        ?enable
        d)
  ;;

  (* For a given node, properly pipeline all of the inputs and return them. *)
  let construct_node_inputs scope ~clocking ~node t =
    let ( -- ) = Scope.naming scope in
    let node_internal = get_node_metadata t node in
    List.mapi (Node.parents node) ~f:(fun i parent ->
      let parent_internal = get_node_metadata t parent in
      let parent_output = Option.value_exn parent_internal.output in
      match node_internal.endpoints with
      | None ->
        if not (all_parents_are_constant ~node)
        then raise_s [%message "All parents need to be Constant!"];
        parent_output
      | Some { start_cycle = node_start; _ } ->
        (* If the parent has timing information, properly pipeline its outputs to the
           inputs of the child. *)
        (match parent_internal.endpoints with
         | Some { end_cycle = parent_end; _ } ->
           pipeline_output_with_name
             scope
             ~name:[%string "%{Node.label node}$input_pipeline$%{i#Int}"]
             ~n:(node_start - parent_end)
             clocking
             parent_output
         | None -> parent_output))
    |> List.mapi ~f:(fun i v ->
      ignore (v.q -- [%string "%{Node.label node}$input$%{i#Int}$q"] : Signal.t);
      ignore
        (v.overflow -- [%string "%{Node.label node}$input$%{i#Int}$node_overflow"]
         : Signal.t);
      v)
  ;;

  let wire_up scope ~clocking ~build_mode t =
    let ( -- ) = Scope.naming scope in
    (* Hashtable to hold the result shared operator interfaces. *)
    let time_and_shared_operator_io_by_tag = Function.Tag.Table.create () in
    (* Traversal order doesn't matter here. *)
    Node.postorder_traversal t.outputs ~f:(fun node ->
      let node_internal = get_node_metadata t node in
      (* Construct the properly pipelined inputs to this operator. *)
      let full_inputs = construct_node_inputs scope ~clocking ~node t in
      let output = Option.value_exn node_internal.output in
      match node with
      | Input _ | Constant _ -> ()
      | Function { metadata; shared; _ } ->
        if shared
        then
          (* This is a shared node, so it will be wired up externally to this module,
             based on the sharing scheme. Add it to the table. *)
          Hashtbl.update time_and_shared_operator_io_by_tag metadata.tag ~f:(fun l ->
            let function_io = { Function.IO.i = full_inputs; o = output } in
            let new_node =
              (Option.value_exn node_internal.endpoints).start_cycle, function_io
            in
            new_node :: Option.value l ~default:[])
        else (
          let%tydi { input_precisions; _ } = get_node_metadata t node in
          (* Create the unshared node, rather than just adding it to the table. *)
          let%tydi { q; overflow } =
            let inputs = List.map full_inputs ~f:(fun { q; overflow = _ } -> q) in
            metadata.create
              (Scope.sub_scope scope (Node.label node))
              ~clocking
              ~build_mode
              ~input_precisions
              inputs
          in
          (* Add the input overflows, with the optional overridden overflow propagation. *)
          let overflow =
            let propagate_input_overflows =
              Option.value
                metadata.propagate_input_overflows
                ~default:
                  (Function.Propagate_input_overflows.default ~latency:metadata.latency)
            in
            let inputs_overflowed =
              propagate_input_overflows ~clocking full_inputs
              |> Fn.flip ( -- ) [%string "%{Node.label node}$output$inputs_overflowed"]
            in
            Signal.( |: ) overflow inputs_overflowed
            -- [%string "%{Node.label node}$output$overflow_including_input"]
          in
          (* Assign the output. *)
          Function.Output.Of_signal.assign output { q; overflow }));
    (* Rearrange the operators before returning. *)
    Hashtbl.map time_and_shared_operator_io_by_tag ~f:Int.Table.of_alist_multi
  ;;

  (* This function wires up all of the internal connections in the computation graph.
     Along the way, it collects and returns, for each function type, a mapping of
     start-time to list of I/O at that start time. *)
  let create scope ~clocking ~build_mode ~input_signal_by_node t =
    (* Construct all the initial output wires for the graph. *)
    construct_wires scope ~input_signal_by_node t;
    (* Go through the graph and wire everything up. *)
    wire_up scope ~clocking ~build_mode t
  ;;

  (* Overflow signals flow through the pipeline, so we just collect the overflow signals
     on the output nodes and reduce them together to determine the overall validity of the
     computation. *)
  let get_overflow t =
    (* Fold through the outputs and reduce together all of the overflow signals. *)
    List.filter_map t.outputs ~f:(fun node ->
      let internal = get_node_metadata t node in
      (* Nodes with no endpoints cannot overflow. *)
      Option.map internal.endpoints ~f:(fun _ ->
        (Option.value_exn internal.output).overflow))
    |> Signal.(reduce ~f:( |: ))
  ;;

  let output t =
    List.map t.outputs ~f:(fun node ->
      (Option.value_exn (get_node_metadata t node).output).q)
  ;;
end
