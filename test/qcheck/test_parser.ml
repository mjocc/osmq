open Osmq
open Test_util

let gen_osm_string =
  let open QCheck2.Gen in
  (* non-whitespace ASCII characters *)
  string_small_of (char_range '!' '~')

let gen_timestamp =
  let open QCheck2.Gen in
  let timestamp_lower_bound = 1072915200 in
  (* unix timestamp for first second of 2004, around when OSM came out *)
  let timestamp_upper_bound = 1796590805 in
  (* current timestamp when I was writing this, don't want future ones to keep data realistic *)
  let+ timestamp_unix = int_range timestamp_lower_bound timestamp_upper_bound in
  timestamp_unix |> Timestamp_helpers.rfc3339_of_int |> Timestamp.of_rfc3339

let gen_id_int =
  let max_id = 100_000_000_000 in
  (* larger than the actual largest OSM one which is ~6 billion i believe *)
  QCheck2.Gen.int_range 1 max_id

let gen_tags_list =
  let open QCheck2.Gen in
  let+ tags_list = list_small (tup2 gen_osm_string gen_osm_string) in
  List.sort_uniq (fun (k1, _) (k2, _) -> compare k1 k2) tags_list
(*remove duplicates from tags list before turning into Tags.t so we don't trigger exception*)

let gen_tags =
  let open QCheck2.Gen in
  let+ tags_list = gen_tags_list in
  Tags.of_list tags_list

let gen_shuffled_tags_list =
  let open QCheck2.Gen in
  let* tags_list = gen_tags_list in
  let+ shuffled_tags_list = shuffle_list tags_list in
  (tags_list, shuffled_tags_list)

let gen_relation_member =
  let open QCheck2.Gen in
  let+ id = gen_id_int
  and+ member_ref_constr =
    oneof_list
      [
        (fun n -> Raw.Relation.Node (Id.node_exn n));
        (fun w -> Raw.Relation.Way (Id.way_exn w));
        (fun r -> Raw.Relation.Relation (Id.relation_exn r));
      ]
  and+ role = option gen_osm_string in
  {
    Raw.Relation.ref = member_ref_constr id;
    role = (match role with Some "" -> None | _ -> role);
    (* we use None to represent an empty role string rather than Some ""*)
  }

let gen_node =
  let open QCheck2.Gen in
  let lat_bound = 900_000_000 in
  let lon_bound = 1_800_000_000 in
  let+ id = gen_id_int
  (* lat and lon are generated as integers and then will be divided by 1e7 to ensure that they have exactly 7.d.p of precision as OSM lat/lon values do *)
  and+ latitude_int = int_range (-lat_bound) lat_bound
  and+ longitude_int = int_range (-lon_bound) lon_bound
  and+ timestamp = option gen_timestamp
  and+ tags = gen_tags in
  Raw.Node
    {
      (* know the generated id is positive so the exception should never occur *)
      id = Id.node_exn id;
      latitude = Float.of_int latitude_int /. 1e7;
      longitude = Float.of_int longitude_int /. 1e7;
      timestamp;
      tags;
    }

let gen_way =
  let open QCheck2.Gen in
  let+ id = gen_id_int
  and+ timestamp = option gen_timestamp
  and+ tags = gen_tags
  and+ nodes = list_small gen_id_int in
  Raw.Way
    {
      (* know the generated id is positive and so _exn is safe here *)
      id = Id.way_exn id;
      timestamp;
      tags;
      nodes = List.map Id.node_exn nodes;
    }

let gen_relation =
  let open QCheck2.Gen in
  let+ id = gen_id_int
  and+ timestamp = option gen_timestamp
  and+ tags = gen_tags
  and+ members = list_small gen_relation_member in
  Raw.Relation
    {
      (* know the generated id is positive and so _exn is safe here *)
      id = Id.relation_exn id;
      timestamp;
      tags;
      members;
    }

let gen_element_list =
  let open QCheck2.Gen in
  list_small (oneof [ gen_node; gen_way; gen_relation ])

let xml_round_trip =
  let print (els, include_bounds) =
    Xml_writer.xml_of_elements ~include_bounds els
  in
  QCheck2.Test.make ~name:"parser round trip" ~count:1000
    (* dynamically change whether we include bounds element or not to test that behaviour as well *)
    (QCheck2.Gen.tup2 gen_element_list QCheck2.Gen.bool) ~print
    (fun (els, include_bounds) ->
      let xml_source = Xml_writer.xml_of_elements ~include_bounds els in
      let parsed_els = Parse_helpers.elements_of_source xml_source in
      List.for_all2 Raw.equal_element parsed_els els
      || QCheck2.Test.fail_reportf
           "@[<v>Original:@,\
            @[<v>%a@]@,\
            @,\
            After conversion/parsing:@,\
            @[<v>%a@]@,\
            @,\
            XML version of original then parsed version: @,\
            %s@,\
            @,\
           \ %s@]"
           (Format.pp_print_list Raw.pp_element)
           els
           (Format.pp_print_list Raw.pp_element)
           parsed_els
           (Xml_writer.xml_of_elements els)
           (Xml_writer.xml_of_elements parsed_els))

let timestamp_round_trip =
  QCheck2.Test.make ~name:"timestamp round trip" gen_timestamp
    ~print:Timestamp.to_rfc3339 (fun ts ->
      Timestamp.equal ts (ts |> Timestamp.to_rfc3339 |> Timestamp.of_rfc3339))

let tags_permutations =
  let pair_printer =
    QCheck2.Print.pair QCheck2.Print.string QCheck2.Print.string
  in
  let tags_printer = QCheck2.Print.list pair_printer in
  let print (orig, shuffled) =
    tags_printer orig ^ "\n\n" ^ tags_printer shuffled
  in
  QCheck2.Test.make ~name:"tag list permutations" ~count:1000
    gen_shuffled_tags_list ~print (fun (orig, shuffled) ->
      Tags.equal (Tags.of_list orig) (Tags.of_list shuffled))

let () =
  QCheck_base_runner.run_tests_main
    [ xml_round_trip; timestamp_round_trip; tags_permutations ]
