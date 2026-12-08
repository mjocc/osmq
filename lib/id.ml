type 'k t = int
type node = [ `Node ]
type way = [ `Way ]
type relation = [ `Relation ]

(* basically just have these so ppx_deriving doesn't need manual annotation
   every time *)
type node_id = node t
type way_id = way t
type relation_id = relation t

let check_pos x = if x > 0 then Some x else None
let node = check_pos
let way = check_pos
let relation = check_pos

exception Non_positive_id

let check_pos_exn x = if x > 0 then x else raise Non_positive_id
let node_exn = check_pos_exn
let way_exn = check_pos_exn
let relation_exn = check_pos_exn
let equal = Int.equal
let equal_node_id = equal
let equal_way_id = equal
let equal_relation_id = equal
let compare = Int.compare
let hash = Hashtbl.hash
let to_string = Int.to_string
let pp ppf x = Format.fprintf ppf "%d" x

(* these are largely also here for ppx_deriving*)
let pp_node_id ppf x = Format.fprintf ppf "n%d" x
let pp_way_id ppf x = Format.fprintf ppf "w%d" x
let pp_relation_id ppf x = Format.fprintf ppf "r%d" x
