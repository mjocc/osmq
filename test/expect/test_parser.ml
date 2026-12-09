open Osmq
open Test_util

let pp_option pp ppf = function
  | None -> Format.pp_print_string ppf "None"
  | Some x -> Format.fprintf ppf "Some %a" pp x

let print_outcome ?label pp f =
  let print pp v =
    match label with
    | None -> Format.printf "@[<v>%a@]@." pp v
    | Some l -> Format.printf "@[<v 2>%s:@,%a@]@." l pp v
  in
  match f () with
  | v -> print pp v
  | exception e -> print Format.pp_print_string (Printexc.to_string e)

let rec remove_single_list_el = function
  | [] -> []
  | x :: xs ->
      (x, xs)
      :: List.map (fun (y, ys) -> (y, x :: ys)) (remove_single_list_el xs)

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
         (pp_option Format.pp_print_string))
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
    (fun tags_list -> print_outcome Tags.pp (fun () -> Tags.of_list tags_list))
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
    let visible_str =
      match visible with Some v -> Printf.sprintf "visible=%S" v | None -> ""
    in
    Parse_helpers.osm_doc
      ({|<node id="1207581088" |} ^ visible_str
     ^ {| version="4" changeset="162875277" timestamp="2025-02-25T04:03:06Z" 
     user="John Doe" uid="13792109" lat="53.7216456" lon="-3.3477673"/>|}
      )
  in
  List.iter
    (fun visible ->
      print_outcome (Format.pp_print_list Raw.pp_element) (fun () ->
          Parse_helpers.elements_of_source (doc visible)))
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
    Xml_parser.Parse_error at 3:70 of input: element has visible="false", indicating this is an export of historic OSM data, which this tool cannot parse properly
    Xml_parser.Parse_error at 3:70 of input: element has visible="whatever", which this tool cannot parse properly
    |}]

let%expect_test
    "parser requires certain attributes on nodes/ways/relations but not others"
    =
  (* TODO write tests like this for tag, nd, and member *)
  let attrs =
    [
      ("id", "1207581088");
      ("visible", "true");
      ("version", "4");
      ("changeset", "162875277");
      ("timestamp", "2025-02-25T04:03:06Z");
      ("user", "John Doe");
      ("uid", "13792109");
      ("lat", "53.7216456");
      ("lon", "-3.3477673");
    ]
  in
  List.iter
    (fun (removed, others) ->
      let doc =
        (* we create a node here w.l.o.g since the same code builds the required
        attribute header for ways and relations too *)
        Parse_helpers.build_xml_element "node" others |> Parse_helpers.osm_doc
      in
      print_outcome
        ~label:(Printf.sprintf "without %s" (fst removed))
        (Format.pp_print_list Raw.pp_element)
        (fun () -> Parse_helpers.elements_of_source doc))
    ((("nothing (i.e. with everything, base case)", ""), attrs)
    :: remove_single_list_el attrs);
  [%expect
    {|
    without nothing (i.e. with everything, base case):
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [] })
    without id:
      Xml_parser.Parse_error at 2:173 of input: required attribute "id" not present in attributes [(visible,"true");
                                                        (version,"4");
                                                        (changeset,"162875277");
                                                        (timestamp,
                                                         "2025-02-25T04:03:06Z");
                                                        (user,"John Doe");
                                                        (uid,"13792109");
                                                        (lat,"53.7216456");
                                                        (lon,"-3.3477673")]
    without visible:
      (Raw.Node
         { Raw.Node.id = n1207581088; latitude = 53.7216456;
           longitude = -3.3477673; timestamp = (Some 2025-02-25T04:03:06Z);
           tags = Tags.t [] })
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
      Xml_parser.Parse_error at 2:172 of input: required attribute "lat" not present in attributes [(id,"1207581088");
                                                         (visible,"true");
                                                         (version,"4");
                                                         (changeset,"162875277");
                                                         (timestamp,
                                                          "2025-02-25T04:03:06Z");
                                                         (user,"John Doe");
                                                         (uid,"13792109");
                                                         (lon,"-3.3477673")]
    without lon:
      Xml_parser.Parse_error at 2:172 of input: required attribute "lon" not present in attributes [(id,"1207581088");
                                                         (visible,"true");
                                                         (version,"4");
                                                         (changeset,"162875277");
                                                         (timestamp,
                                                          "2025-02-25T04:03:06Z");
                                                         (user,"John Doe");
                                                         (uid,"13792109");
                                                         (lat,"53.7216456")]
    |}]
