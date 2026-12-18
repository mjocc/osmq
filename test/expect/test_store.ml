open Osmq
open Test_util

type extract_stats = {
  node_count : int;
  way_count : int;
  relation_count : int;
  with_tags_count : int;
  lacking_timestamp_count : int;
}
[@@deriving show]

let%expect_test "store load raises on duplicate ids" =
  (* w.l.o.g just look at nodes for duplicates within kind *)
  let open Xml_writer in
  let open Parse_helpers in
  let doc1 =
    [
      Tag ("node", example_node_attrs |> update_attr "id" (Some "123"), []);
      Tag ("node", example_node_attrs |> update_attr "id" (Some "1234"), []);
      Tag ("node", example_node_attrs |> update_attr "id" (Some "123"), []);
    ]
    |> osm_doc
  in
  let doc2 =
    [
      Tag ("node", example_node_attrs |> update_attr "id" (Some "123"), []);
      Tag ("node", example_node_attrs |> update_attr "id" (Some "123"), []);
      Tag ("node", example_node_attrs |> update_attr "id" (Some "1234"), []);
    ]
    |> osm_doc
  in
  let doc3 =
    [
      Tag ("node", example_node_attrs |> update_attr "id" (Some "123"), []);
      Tag ("way", example_node_attrs |> update_attr "id" (Some "1234"), []);
      Tag ("way", example_node_attrs |> update_attr "id" (Some "123"), []);
    ]
    |> osm_doc
  in
  Print_helpers.print_outcome ~label:"separated duplicates" Store.pp (fun () ->
      Store.load (Xml_parser.String doc1));
  Print_helpers.print_outcome ~label:"neighbouring duplicates" Store.pp
    (fun () -> Store.load (Xml_parser.String doc2));
  Print_helpers.print_outcome ~label:"separate kind duplicates" Store.pp
    (fun () -> Store.load (Xml_parser.String doc3));
  [%expect
    {|
    separated duplicates:
      Osmq.Store.Duplicate_ids("123")
    neighbouring duplicates:
      Osmq.Store.Duplicate_ids("123")
    separate kind duplicates:
      { Store.nodes =
        [|{ Raw.Node.id = n123; latitude = 53.7216456; longitude = -3.3477673;
            timestamp = (Some 2025-02-25T04:03:06Z); tags = Tags.t [] }
          |];
        ways =
        [|{ Raw.Way.id = w123; timestamp = (Some 2025-02-25T04:03:06Z);
            tags = Tags.t []; nodes = [] };
          { Raw.Way.id = w1234; timestamp = (Some 2025-02-25T04:03:06Z);
            tags = Tags.t []; nodes = [] }
          |];
        relations = [||] }
    |}]

let%expect_test "real extract is loaded into store from file correctly" =
  let node_to_print = Id.node_exn 3619684965 in
  let way_to_print = Id.way_exn 31770339 in
  let relation_to_print = Id.relation_exn 1840656 in
  let store = Store.load (Xml_parser.File "data/extract.osm") in
  let num_nodes =
    Store.fold_nodes
      (fun count n ->
        if Id.equal n.id node_to_print then Format.printf "%a@." Raw.Node.pp n;
        count + 1)
      0 store
  in
  let num_ways =
    Store.fold_ways
      (fun count w ->
        if Id.equal w.id way_to_print then Format.printf "%a@." Raw.Way.pp w;
        count + 1)
      0 store
  in
  let num_relations =
    Store.fold_relations
      (fun count r ->
        if Id.equal r.id relation_to_print then
          Format.printf "%a@." Raw.Relation.pp r;
        count + 1)
      0 store
  in
  Printf.printf "Number of nodes, ways, relations found: %d, %d, %d" num_nodes
    num_ways num_relations;
  [%expect
    {|
    { Raw.Node.id = n3619684965; latitude = 52.2022571; longitude = 0.1182752;
      timestamp = (Some 2026-07-31T10:42:08Z);
      tags =
      Tags.t [addr:city="Cambridge"  addr:housenumber="2"
                addr:postcode="CB2 3RD"  addr:street="Botolph Lane"]
      }
    { Raw.Way.id = w31770339; timestamp = (Some 2024-04-12T16:44:38Z);
      tags =
      Tags.t [addr:city="Cambridge"  addr:country="GB"  building="university"
                name="Red Buildings"  nohousenumber="yes"
                operator="Pembroke College (University of Cambridge)"
                ref="PEM013"];
      nodes =
      [n152512699; n1643701588; n355647257; n1643701592; n1643701591;
        n1498617965; n355709983; n1498617964; n1498617940; n1498617938;
        n355647258; n152512692; n152512699]
      }
    { Raw.Relation.id = r1840656; timestamp = (Some 2020-02-22T13:16:59Z);
      tags =
      Tags.t [addr:city="Cambridge"  addr:country="GB"  building="university"
                name="Chimney Court"
                operator="Pembroke College (University of Cambridge)"
                ref="PEM019"  type="multipolygon"];
      members =
      [{ Raw.Relation.ref = (Raw.Relation.Way w136601304); role = (Some "outer")
         };
        { Raw.Relation.ref = (Raw.Relation.Way w136601346); role = (Some "inner")
          }
        ]
      }
    Number of nodes, ways, relations found: 1676, 267, 19
    |}]
