open Osmq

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
