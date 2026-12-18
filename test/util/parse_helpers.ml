open Osmq

let example_node_attrs =
  [
    ("id", "1207581088");
    ("version", "4");
    ("changeset", "162875277");
    ("visible", "true");
    ("timestamp", "2025-02-25T04:03:06Z");
    ("user", "John Doe");
    ("uid", "13792109");
    ("lat", "53.7216456");
    ("lon", "-3.3477673");
  ]

(* ways and relations have the same attribute set *)
let example_way_relation_attrs =
  [
    ("id", "1207581088");
    ("version", "4");
    ("changeset", "162875277");
    ("visible", "true");
    ("timestamp", "2025-02-25T04:03:06Z");
    ("user", "John Doe");
    ("uid", "13792109");
  ]

(** [update_attr attr new_val attrs] removes the [attr]ibute from the [attrs]
    list if [new_val] is [None] or updates it to the value [v] if [new_val] is
    [Some v].*)
let update_attr attr new_val attrs =
  List.filter_map
    (fun (attr', old_val) ->
      if String.equal attr attr' then Option.map (fun v -> (attr', v)) new_val
      else Some (attr', old_val))
    attrs

let elements_of_source source =
  let rev_els =
    Xml_parser.fold (fun acc el -> el :: acc) [] (Xml_parser.String source)
  in
  List.rev rev_els

let rec remove_single_list_el = function
  | [] -> []
  | x :: xs ->
      (x, xs)
      :: List.map (fun (y, ys) -> (y, x :: ys)) (remove_single_list_el xs)

let print_without_each_attr attrs_to_doc attrs =
  List.iter
    (fun (removed, others) ->
      let doc = attrs_to_doc others in
      Print_helpers.print_outcome
        ~label:(Printf.sprintf "without %s" (fst removed))
        (Format.pp_print_list Raw.pp_element)
        (fun () -> elements_of_source doc))
    ((("nothing (i.e. with everything, base case)", ""), attrs)
    :: remove_single_list_el attrs)
