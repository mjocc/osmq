open Osmq

let elements_of_source source =
  let rev_els =
    Xml_parser.fold (fun acc el -> el :: acc) [] (Xml_parser.String source)
  in
  List.rev rev_els

let osm_doc xml_els =
  {|<?xml version="1.0" encoding="UTF-8"?>
<osm version="0.6">|} ^ xml_els
  ^ {| </osm> |}

let build_xml_element ?(self_closing = true) name attrs =
  let attrs_str =
    String.concat " "
      (List.map (fun (k, v) -> Printf.sprintf "%s=%S" k v) attrs)
  in
  Printf.sprintf "<%s %s %s>" name attrs_str (if self_closing then "/" else "")
