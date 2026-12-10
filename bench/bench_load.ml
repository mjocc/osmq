(** Benchmark to test the performance of loading/parsing an OSM file
    before/after optimisations. *)

open Osmq

(* [osm_xml] type structure*)
type elements = {
  nodes : Raw.Node.t list;
  ways : Raw.Way.t list;
  relations : Raw.Relation.t list;
}

let () =
  if Array.length Sys.argv <= 2 then
    failwith
      "need to pass two arguments: filename to read from and id of a way in \
       the file to check it parsed correctly.";
  let filename = Sys.argv.(1) in
  let way_id_to_check = Sys.argv.(2) in
  let els =
    Xml_parser.fold
      (fun els -> function
        | Raw.Node n -> { els with nodes = n :: els.nodes }
        | Raw.Way w -> { els with ways = w :: els.ways }
        | Raw.Relation r -> { els with relations = r :: els.relations })
      { nodes = []; ways = []; relations = [] }
      (Xml_parser.File filename)
  in
  let way_to_check =
    List.find_opt
      (fun way ->
        Id.equal way.Raw.Way.id (Id.way_exn (int_of_string way_id_to_check)))
      els.ways
  in
  Format.printf "%a@." Raw.Way.pp
    (match way_to_check with
    | Some w -> w
    | None -> failwith "test way not found")
