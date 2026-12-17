open Osmq
open Test_util
open Generators

type ('el, 'id) lookup_case = { elements : 'el list; absent_ids : 'id list }
[@@deriving show]

type store_case = {
  nodes : (Raw.Node.t, Id.node_id) lookup_case;
  ways : (Raw.Way.t, Id.way_id) lookup_case;
  relations : (Raw.Relation.t, Id.relation_id) lookup_case;
}
[@@deriving show]

(** Remove duplicates from generated list, we test that it raises on a duplicate
    separately.*)
let rec dedup_els_by_id get_id = function
  | el :: els ->
      let el_id = get_id el in
      el
      :: dedup_els_by_id get_id
           (List.filter (fun el2 -> not (Id.equal el_id (get_id el2))) els)
  | [] -> []

let filter_gen_ids existing_ids ids =
  let filter_out_existing ids' =
    List.filter
      (fun id ->
        List.for_all
          (fun existing_id -> not (Id.equal id existing_id))
          existing_ids)
      ids'
  in
  ids |> dedup_els_by_id Fun.id |> filter_out_existing

let gen_store_case =
  let open QCheck2.Gen in
  let* nodes = list_small gen_node
  and* ways = list_small gen_way
  and* relations = list_small gen_relation in
  let nodes = dedup_els_by_id Raw.Node.id nodes in
  let ways = dedup_els_by_id Raw.Way.id ways in
  let relations = dedup_els_by_id Raw.Relation.id relations in
  let+ node_ids =
    list_small (gen_id_int >|= Id.node_exn)
    >|= filter_gen_ids (List.map Raw.Node.id nodes)
  and+ way_ids =
    list_small (gen_id_int >|= Id.way_exn)
    >|= filter_gen_ids (List.map Raw.Way.id ways)
  and+ relation_ids =
    list_small (gen_id_int >|= Id.relation_exn)
    >|= filter_gen_ids (List.map Raw.Relation.id relations)
  in
  {
    nodes = { elements = nodes; absent_ids = node_ids };
    ways = { elements = ways; absent_ids = way_ids };
    relations = { elements = relations; absent_ids = relation_ids };
  }

let els_of_store_case store_case =
  List.map (fun n -> Raw.Node n) store_case.nodes.elements
  @ List.map (fun w -> Raw.Way w) store_case.ways.elements
  @ List.map (fun r -> Raw.Relation r) store_case.relations.elements

let elements_present store get_id els_eq store_find elements =
  List.for_all
    (fun el ->
      match store_find (get_id el) store with
      | Some el' -> els_eq el el'
      | None -> false)
    elements

let absent_ids_absent store store_find absent_ids =
  List.for_all (fun id -> Option.is_none (store_find id store)) absent_ids

let find_opt_correct =
  QCheck2.Test.make ~name:"store finds exactly the loaded elements"
    gen_store_case ~print:show_store_case (fun store_case ->
      let els = els_of_store_case store_case in
      let xml_source = Xml_writer.xml_of_elements els in
      let store = Store.load (Xml_parser.String xml_source) in
      let kind_valid get_id els_eq store_find store_case_kind =
        elements_present store get_id els_eq store_find store_case_kind.elements
        && absent_ids_absent store store_find store_case_kind.absent_ids
      in
      kind_valid Raw.Node.id Raw.Node.equal Store.find_node_opt store_case.nodes
      && kind_valid Raw.Way.id Raw.Way.equal Store.find_way_opt store_case.ways
      && kind_valid Raw.Relation.id Raw.Relation.equal Store.find_relation_opt
           store_case.relations)

let filter_by_mask items mask =
  List.fold_right2
    (fun item keep acc -> if keep then item :: acc else acc)
    items mask []

let gen_el_subset =
  let open QCheck2.Gen in
  (* do this rather than just normal els list generator to make sure we get deduplicated per-kind ones *)
  let* els = gen_store_case >|= els_of_store_case in
  let+ mask = list_size (pure (List.length els)) bool in
  (els, filter_by_mask els mask)

let keep_correct =
  QCheck2.Test.make
    ~name:"store keep argument is applied to decide what to keep" gen_el_subset
    ~print:(fun (els, subset) ->
      Xml_writer.xml_of_elements els
      ^ "\n*************\n WITH SUBSET TO KEEP: \n"
      ^ Xml_writer.xml_of_elements subset)
    (fun (els, subset) ->
      let xml_source = Xml_writer.xml_of_elements els in
      let store =
        Store.load
          ~keep:(fun el -> List.mem el subset)
          (Xml_parser.String xml_source)
      in
      let kind_subset f_match =
        List.filter_map
          (fun el -> if List.mem el subset then f_match el else None)
          els
      in
      let absent_kind_ids f_match =
        List.filter_map
          (fun el -> if List.mem el subset then None else f_match el)
          els
      in
      let subset_nodes =
        kind_subset (function Raw.Node n -> Some n | _ -> None)
      in
      let subset_ways =
        kind_subset (function Raw.Way w -> Some w | _ -> None)
      in
      let subset_relations =
        kind_subset (function Raw.Relation r -> Some r | _ -> None)
      in
      let absent_node_ids =
        absent_kind_ids (function Raw.Node n -> Some n.id | _ -> None)
      in
      let absent_way_ids =
        absent_kind_ids (function Raw.Way w -> Some w.id | _ -> None)
      in
      let absent_relation_ids =
        absent_kind_ids (function Raw.Relation r -> Some r.id | _ -> None)
      in
      let kind_valid get_id els_eq store_find subset_kind absent_kind_ids =
        elements_present store get_id els_eq store_find subset_kind
        && absent_ids_absent store store_find absent_kind_ids
      in
      kind_valid Raw.Node.id Raw.Node.equal Store.find_node_opt subset_nodes
        absent_node_ids
      && kind_valid Raw.Way.id Raw.Way.equal Store.find_way_opt subset_ways
           absent_way_ids
      && kind_valid Raw.Relation.id Raw.Relation.equal Store.find_relation_opt
           subset_relations absent_relation_ids)

let fold_ascending =
  QCheck2.Test.make
    ~name:"Store.fold gives the same IDs as went in in ascending order"
    ~print:show_store_case gen_store_case (fun store_case ->
      let xml_source =
        Xml_writer.xml_of_elements (els_of_store_case store_case)
      in
      let store = Store.load (Xml_parser.String xml_source) in
      let fold_ascending fold get_id els =
        let orig_ids = List.map get_id els |> List.stable_sort Id.compare in
        fold (fun acc el -> el :: acc) [] store
        |> List.rev |> List.map get_id
        |> List.equal Id.equal orig_ids
      in
      fold_ascending Store.fold_nodes Raw.Node.id store_case.nodes.elements
      && fold_ascending Store.fold_ways Raw.Way.id store_case.ways.elements
      && fold_ascending Store.fold_relations Raw.Relation.id
           store_case.relations.elements)
