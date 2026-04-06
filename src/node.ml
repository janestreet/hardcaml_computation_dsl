open Core

type t =
  | Input of
      { id : int
      ; label : string
      ; precision : Precision.t
      ; latency : int
      }
  | Function of
      { id : int
      ; label : string option
      ; metadata : Function.Metadata.t
      ; shared : bool
      ; inputs : t list
      ; precision : Precision.t
      }
  | Constant of
      { id : int
      ; label : string
      ; precision : Precision.t
      ; value : int option
      }
[@@deriving sexp_of]

let id = ref 0
let reset_ids () = id := 0

let new_id () =
  Int.incr id;
  !id
;;

(* Getters *)

let id = function
  | Input { id; _ } | Function { id; _ } | Constant { id; _ } -> id
;;

let type_ = function
  | Input _ -> "Input"
  | Function { metadata; _ } -> [%string "Function (%{metadata#Function.Metadata})"]
  | Constant { value; _ } ->
    let value_str =
      Option.map value ~f:(fun v -> [%string " (%{v#Int})"]) |> Option.value ~default:""
    in
    [%string "Constant%{value_str}"]
;;

let label = function
  | Input { label; _ } | Constant { label; _ } -> label
  | Function { label; metadata; _ } ->
    (match label with
     | Some label -> label
     | None ->
       let legalize_char_for_hardcaml c =
         if Char.equal c ' ' || Char.equal c '\\' || not (Char.is_print c) then '_' else c
       in
       String.map metadata.tag ~f:legalize_char_for_hardcaml)
;;

let is_input = function
  | Input _ -> true
  | _ -> false
;;

let is_constant = function
  | Constant _ -> true
  | _ -> false
;;

let parents = function
  | Input _ | Constant _ -> []
  | Function { inputs; _ } -> inputs
;;

let precision = function
  | Input { precision; _ } | Constant { precision; _ } | Function { precision; _ } ->
    precision
;;

let latency = function
  | Input _ -> Some 0
  | Function { metadata = { latency; _ }; _ } -> Some latency
  | Constant _ -> None
;;

(* Constructors *)

let input ?(latency = 0) ~label ~precision () =
  Input { label; id = new_id (); precision; latency }
;;

let constant ?value ~label ~(precision : Precision.t) () =
  if Precision.width precision <= 0
  then
    raise_s
      [%message
        "Constant width must be positive!"
          (precision : Precision.t)
          (value : int option)
          (label : string)];
  Constant { label; id = new_id (); precision; value }
;;

let generic_function ?label ~metadata ~shared inputs =
  Function
    { id = new_id ()
    ; label
    ; metadata
    ; inputs
    ; shared
    ; precision = List.map ~f:precision inputs |> metadata.infer_output_precision
    }
;;

(* Traversals *)
module Traversal_order = struct
  type t =
    | Pre
    | Post
  [@@deriving equal ~localize]
end

let traverse ~order t_list ~f =
  let visited = Int.Hash_set.create () in
  let rec helper ~order t ~f =
    if not (Hash_set.mem visited (id t))
    then (
      Hash_set.add visited (id t);
      if Traversal_order.equal order Pre then f t;
      (match t with
       | Input _ | Constant _ -> ()
       | Function { inputs; _ } -> List.iter inputs ~f:(helper ~order ~f));
      if Traversal_order.equal order Post then f t)
  in
  List.iter t_list ~f:(helper ~order ~f)
;;

let preorder_traversal = traverse ~order:Pre
let postorder_traversal = traverse ~order:Post
