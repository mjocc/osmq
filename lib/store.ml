type t = {
  nodes : Raw.Node.t array;
  ways : Raw.Way.t array;
  relations : Raw.Relation.t array;
}
[@@deriving show]

exception Duplicate_ids of string

(** Returns [true] if a sort was done and [false] otherwise. OSM XML is usually
    given in sorted order anyway so the cheap sorted check at the start stops us
    needing to do a sort in most cases.*)
let sort_arr get_id arr =
  let len = Array.length arr in
  let rec sorted i =
    if i < len then
      Id.compare (get_id arr.(i - 1)) (get_id arr.(i)) < 0 && sorted (i + 1)
    else true
  in
  let sort_needed = not (sorted 1) in
  if sort_needed then
    Array.stable_sort (fun el1 el2 -> Id.compare (get_id el1) (get_id el2)) arr;
  sort_needed

let check_for_duplicates get_id arr =
  for i = 1 to Array.length arr - 1 do
    if Id.compare (get_id arr.(i - 1)) (get_id arr.(i)) = 0 then
      raise (Duplicate_ids (arr.(i) |> get_id |> Id.to_string))
  done

(** Ensure that [arr] is sorted and contains no duplicates, sorting if it isn't
    and raising on duplicates *)
let normalise_arr get_id arr =
  let sort_done = sort_arr get_id arr in
  (* only need to check for duplicates if the strictly increasing sort test failed and a sort was required *)
  if sort_done then check_for_duplicates get_id arr

let load ?(keep = fun _ -> true) source =
  let nodes = Dynarray.create () in
  let ways = Dynarray.create () in
  let relations = Dynarray.create () in
  Xml_parser.iter
    (fun el ->
      if keep el then
        match el with
        | Raw.Node n -> Dynarray.add_last nodes n
        | Raw.Way w -> Dynarray.add_last ways w
        | Raw.Relation r -> Dynarray.add_last relations r)
    source;
  let nodes_arr = Dynarray.to_array nodes in
  let ways_arr = Dynarray.to_array ways in
  let relations_arr = Dynarray.to_array relations in
  normalise_arr Raw.Node.id nodes_arr;
  normalise_arr Raw.Way.id ways_arr;
  normalise_arr Raw.Relation.id relations_arr;
  { nodes = nodes_arr; ways = ways_arr; relations = relations_arr }

let binary_search get_id target arr =
  let rec aux low high =
    if low > high then None
    else
      let mid = low + ((high - low) / 2) in
      let c = Id.compare target (get_id arr.(mid)) in
      if c = 0 then Some mid
      else if c < 0 then aux low (mid - 1)
      else aux (mid + 1) high
  in
  aux 0 (Array.length arr - 1)

let nodes store = store.nodes
let ways store = store.ways
let relations store = store.relations

let find_el get_id get_arr target_id store =
  let arr = get_arr store in
  match binary_search get_id target_id arr with
  | Some el_index -> Some arr.(el_index)
  | None -> None

let find_node_opt = find_el Raw.Node.id nodes
let find_way_opt = find_el Raw.Way.id ways
let find_relation_opt = find_el Raw.Relation.id relations

let fold_els get_arr f acc store =
  let arr = get_arr store in
  Array.fold_left f acc arr

let fold_nodes f acc store = fold_els nodes f acc store
let fold_ways f acc store = fold_els ways f acc store
let fold_relations f acc store = fold_els relations f acc store
