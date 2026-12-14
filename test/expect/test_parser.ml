open Osmq
open Test_util

let example_node_attrs =
  [
    ("id", "1207581088");
    ("version", "4");
    ("changeset", "162875277");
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
    ("timestamp", "2025-02-25T04:03:06Z");
    ("user", "John Doe");
    ("uid", "13792109");
  ]

let%expect_test "test utils rfc3339_of_int converts accurately" =
  Printf.printf "%s" (Timestamp_helpers.rfc3339_of_int 1700000000);
  [%expect {| 2023-11-14T22:13:20Z |}]

let%expect_test "id constructor correct at boundaries" =
  let id_kinds id =
    [
      id |> Id.node |> Option.map Id.to_string;
      id |> Id.way |> Option.map Id.to_string;
      id |> Id.relation |> Option.map Id.to_string;
    ]
  in
  for test_int = -1 to 1 do
    Format.printf "test case %d: %a@." test_int
      (Format.pp_print_list
         ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
         (Print_helpers.pp_option Format.pp_print_string))
      (id_kinds test_int)
  done;
  [%expect
    {|
    test case -1: None, None, None
    test case 0: None, None, None
    test case 1: Some 1, Some 1, Some 1
    |}]

let%expect_test "tags constructor raises on duplicate keys" =
  List.iter
    (fun tags_list ->
      Print_helpers.print_outcome Tags.pp (fun () -> Tags.of_list tags_list))
    [
      (* different values *)
      [ ("k1", "v1"); ("k1", "v2") ];
      (* same values *)
      [ ("k1", "v1"); ("k1", "v1") ];
      (* far apart + check ordering of old_value vs new_value *)
      [ ("k0", "v"); ("k1", "v2"); ("k2", "v"); ("k1", "v1"); ("k3", "v2") ];
    ];
  [%expect
    {|
    Osmq.Tags.Duplicate_key("k1", "v1", "v2")
    Osmq.Tags.Duplicate_key("k1", "v1", "v1")
    Osmq.Tags.Duplicate_key("k1", "v2", "v1")
    |}]

let%expect_test "parser raises on `visible` present and != true" =
  let doc visible =
    let visible_attr =
      match visible with Some v -> [ ("visible", v) ] | None -> []
    in
    Xml_writer.Tag ("node", example_node_attrs @ visible_attr, [])
    |> Xml_writer.osm_doc
  in
  List.iter
    (fun visible ->
      Print_helpers.print_outcome (Format.pp_print_list Raw.pp_element)
        (fun () -> Parse_helpers.elements_of_source (doc visible)))
    [ Some "true"; None; Some "false"; Some "whatever" ];
  [%expect
    {|
    (Raw.Node
       { Raw.Node.id = n1207581088; latitude = 53.7216456;
         longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
         tags = Tags.t [] })
    (Raw.Node
       { Raw.Node.id = n1207581088; latitude = 53.7216456;
         longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
         tags = Tags.t [] })
    Xml_parser.Parse_error at 3:172 of input: element has visible="false", indicating this is an export of historic OSM data, which this tool cannot parse properly
    Xml_parser.Parse_error at 3:175 of input: element has visible="whatever", which this tool cannot parse properly
    |}]

let%expect_test
    "parser requires certain attributes on nodes/ways/relations but not others"
    =
  let attrs = ("visible", "true") :: example_node_attrs in
  let attrs_to_doc others =
    (* we create a node here w.l.o.g since the same code builds the required
        attribute header for ways and relations too *)
    let open Xml_writer in
    Tag ("node", others, []) |> osm_doc
  in
  Parse_helpers.print_without_each_attr attrs_to_doc attrs;
  [%expect
    {|
    without nothing (i.e. with everything, base case):
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [] })
    without visible:
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [] })
    without id:
      Xml_parser.Parse_error at 3:155 of input: required attribute "id" not present in attributes [(visible,"true");
                                                        (version,"4");
                                                        (changeset,"162875277");
                                                        (timestamp,
                                                         "2025-02-25T04:03:06Z");
                                                        (user,"John Doe");
                                                        (uid,"13792109");
                                                        (lat,"53.7216456");
                                                        (lon,"-3.3477673")]
    without version:
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [] })
    without changeset:
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [] })
    without timestamp:
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = None; tags = Tags.t [] })
    without user:
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [] })
    without uid:
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [] })
    without lat:
      Xml_parser.Parse_error at 3:154 of input: required attribute "lat" not present in attributes [(visible,"true");
                                                         (id,"1207581088");
                                                         (version,"4");
                                                         (changeset,"162875277");
                                                         (timestamp,
                                                          "2025-02-25T04:03:06Z");
                                                         (user,"John Doe");
                                                         (uid,"13792109");
                                                         (lon,"-3.3477673")]
    without lon:
      Xml_parser.Parse_error at 3:154 of input: required attribute "lon" not present in attributes [(visible,"true");
                                                         (id,"1207581088");
                                                         (version,"4");
                                                         (changeset,"162875277");
                                                         (timestamp,
                                                          "2025-02-25T04:03:06Z");
                                                         (user,"John Doe");
                                                         (uid,"13792109");
                                                         (lat,"53.7216456")]
    |}]

let%expect_test "parser requires keys and values on `tag`s" =
  let attrs = [ ("k", "barrier"); ("v", "gate") ] in
  let attrs_to_doc others =
    let open Xml_writer in
    Tag ("node", example_node_attrs, [ Tag ("tag", others, []) ]) |> osm_doc
  in
  Parse_helpers.print_without_each_attr attrs_to_doc attrs;
  [%expect
    {|
    without nothing (i.e. with everything, base case):
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [barrier="gate"] })
    without k:
      Xml_parser.Parse_error at 3:156 of input: required attribute "k" not present in attributes [(v,"gate")]
    without v:
      Xml_parser.Parse_error at 3:156 of input: required attribute "v" not present in attributes [(k,"barrier")]
    |}]

let%expect_test "parser requires certain attributes on `nd`s but not others" =
  let attrs = [ ("ref", "14360009758") ] in
  let attrs_to_doc others =
    let open Xml_writer in
    Tag ("way", example_way_relation_attrs, [ Tag ("nd", others, []) ])
    |> osm_doc
  in
  Parse_helpers.print_without_each_attr attrs_to_doc attrs;
  [%expect
    {|
    without nothing (i.e. with everything, base case):
      (Raw.Way
         { Raw.Way.id = w1207581088; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t []; nodes = [n14360009758] })
    without ref:
      Xml_parser.Parse_error at 3:121 of input: required attribute "ref" not present in attributes []
    |}]

let%expect_test "parser requires certain attributes on `member`s but not others"
    =
  let attrs = [ ("type", "way"); ("ref", "8011740"); ("role", "outer") ] in
  let attrs_to_doc others =
    let open Xml_writer in
    Tag ("relation", example_way_relation_attrs, [ Tag ("member", others, []) ])
    |> osm_doc
  in
  Parse_helpers.print_without_each_attr attrs_to_doc attrs;
  [%expect
    {|
    without nothing (i.e. with everything, base case):
      (Raw.Relation
         { Raw.Relation.id = r1207581088;
           timestamp = (Some 2025-02-25T04:03:06Z); tags = Tags.t [];
           members =
           [{ Raw.Relation.ref = (Raw.Relation.Way w8011740);
              role = (Some "outer") }
             ]
           })
    without type:
      Xml_parser.Parse_error at 3:126 of input: required attribute "type" not present in attributes [(ref,"8011740");
                                                          (role,"outer")]
    without ref:
      Xml_parser.Parse_error at 3:126 of input: required attribute "ref" not present in attributes [(type,"way");
                                                         (role,"outer")]
    without role:
      Xml_parser.Parse_error at 3:126 of input: required attribute "role" not present in attributes [(type,"way");
                                                          (ref,"8011740")]
    |}]

let%expect_test "trying to parse an empty source should fail" =
  Print_helpers.print_outcome (Format.pp_print_list Raw.pp_element) (fun () ->
      Xml_parser.fold (fun acc x -> x :: acc) [] (Xml_parser.String ""));
  [%expect
    {| Xml_parser.Parse_error at 1:1 of input: malformed xml - unexpected end of input |}]

type extract_stats = {
  node_count : int;
  way_count : int;
  relation_count : int;
  with_tags_count : int;
  lacking_timestamp_count : int;
}
[@@deriving show]

let%expect_test "real extract is parsed from file correctly" =
  let node_to_print = Id.node_exn 3619684965 in
  let way_to_print = Id.way_exn 31770339 in
  let relation_to_print = Id.relation_exn 1840656 in
  let stats () =
    Xml_parser.fold
      (fun extract_stats el ->
        let update_el_counts counts =
          match el with
          | Raw.Node _ -> { counts with node_count = counts.node_count + 1 }
          | Raw.Way _ -> { counts with way_count = counts.way_count + 1 }
          | Raw.Relation _ ->
              { counts with relation_count = counts.relation_count + 1 }
        in
        let update_tag_counts counts =
          if Tags.is_empty (Raw.tags el) then counts
          else { counts with with_tags_count = counts.with_tags_count + 1 }
        in
        let update_lacking_timestamp_counts counts =
          if Option.is_none (Raw.timestamp el) then
            {
              counts with
              lacking_timestamp_count = counts.lacking_timestamp_count + 1;
            }
          else counts
        in
        (* print the elements we want if they're present then update the stats *)
        (match el with
        | Raw.Node n ->
            if Id.equal n.id node_to_print then
              Format.printf "%a@." Raw.Node.pp n
        | Raw.Way w ->
            if Id.equal w.id way_to_print then Format.printf "%a@." Raw.Way.pp w
        | Raw.Relation r ->
            if Id.equal r.id relation_to_print then
              Format.printf "%a@." Raw.Relation.pp r);
        extract_stats |> update_el_counts |> update_tag_counts
        |> update_lacking_timestamp_counts)
      {
        node_count = 0;
        way_count = 0;
        relation_count = 0;
        with_tags_count = 0;
        lacking_timestamp_count = 0;
      }
      (Xml_parser.File "data/extract.osm")
  in
  Print_helpers.print_outcome pp_extract_stats stats;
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
    { Test_parser.node_count = 1676; way_count = 267; relation_count = 19;
      with_tags_count = 582; lacking_timestamp_count = 0 }
    |}]

let%expect_test "attributes are white space normalised" =
  let doc =
    let open Xml_writer in
    (* w.l.o.g test attribute normalisation on `tag` tags *)
    Tag
      ( "node",
        example_node_attrs,
        [
          Tag
            ( "tag",
              [
                ("k", "  leading and trailing spaces ");
                ("v", "run     of     spaces");
              ],
              [] );
          Tag ("tag", [ ("k", "tab\tcharacter"); ("v", "new\nline") ], []);
        ] )
    |> osm_doc
  in
  Xml_parser.iter
    (fun el -> Format.printf "%a@." Raw.pp_element el)
    (Xml_parser.String doc);
  [%expect
    {|
    (Raw.Node
       { Raw.Node.id = n1207581088; latitude = 53.7216456;
         longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
         tags =
         Tags.t [leading and trailing spaces="run of spaces"
                   tab character="new line"]
         })
    |}]
