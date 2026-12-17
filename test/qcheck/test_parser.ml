open Osmq
open Test_util
open Generators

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
  QCheck2.Test.make ~name:"timestamp round trip" gen_timestamp ~count:1000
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
