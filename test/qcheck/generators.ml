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
  List.sort_uniq (fun (k1, _) (k2, _) -> String.compare k1 k2) tags_list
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
  {
    (* know the generated id is positive so the exception should never occur *)
    Raw.Node.id = Id.node_exn id;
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
  {
    (* know the generated id is positive and so _exn is safe here *)
    Raw.Way.id = Id.way_exn id;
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
  {
    (* know the generated id is positive and so _exn is safe here *)
    Raw.Relation.id = Id.relation_exn id;
    timestamp;
    tags;
    members;
  }

let gen_element_list =
  let open QCheck2.Gen in
  list_small
    (oneof
       [
         (gen_node >|= fun n -> Raw.Node n);
         (gen_way >|= fun w -> Raw.Way w);
         (gen_relation >|= fun r -> Raw.Relation r);
       ])
