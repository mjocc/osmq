open Osmq

type elements = {
  nodes : Raw.Node.t list;
  ways : Raw.Way.t list;
  relations : Raw.Relation.t list;
}
[@@deriving show]

module Node_tbl = Hashtbl.Make (struct
  type t = Id.node_id

  let equal = Id.equal
  let hash = Id.hash
end)

module Way_tbl = Hashtbl.Make (struct
  type t = Id.way_id

  let equal = Id.equal
  let hash = Id.hash
end)

module Relation_tbl = Hashtbl.Make (struct
  type t = Id.relation_id

  let equal = Id.equal
  let hash = Id.hash
end)

let () =
  let nodes = Node_tbl.create 1024 in
  let ways = Way_tbl.create 1024 in
  let relations = Relation_tbl.create 1024 in
  Xml_parser.iter
    (fun el ->
      match el with
      | Raw.Node n -> Node_tbl.add nodes n.id n
      | Raw.Way w -> Way_tbl.add ways w.id w
      | Raw.Relation r -> Relation_tbl.add relations r.id r)
    (Xml_parser.File Sys.argv.(1));
  let print_way_opt w_id =
    let way = Way_tbl.find_opt ways (Id.way_exn w_id) in
    Format.printf "%a@." (Format.pp_print_option Raw.Way.pp) way
  in
  print_endline (Way_tbl.length ways |> string_of_int);
  print_way_opt 1881406;
  print_way_opt 3993043;
  print_way_opt 15387748;
  print_way_opt 484434208;
  print_endline
    ((nodes, ways, relations) |> Obj.repr |> Obj.reachable_words
   |> string_of_int)

(** TODO if actually going to have some sort of cli tool type thing in here,
    need to catch Parse_error exceptions and print a nice message properly*)
