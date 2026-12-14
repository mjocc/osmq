open Osmq

type elements = {
  nodes : Raw.Node.t list;
  ways : Raw.Way.t list;
  relations : Raw.Relation.t list;
}
[@@deriving show]

let binary_search cmp target arr =
  let rec aux low high =
    if low > high then None
    else
      let mid = low + ((high - low) / 2) in
      let c = cmp target arr.(mid) in
      if c = 0 then Some mid
      else if c < 0 then aux low (mid - 1)
      else aux (mid + 1) high
  in
  aux 0 (Array.length arr - 1)

let () =
  let exception Non_increasing_id of (string * string) in
  let nodes = Dynarray.create () in
  let ways = Dynarray.create () in
  let relations = Dynarray.create () in
  let gt_last_id get_id new_id arr =
    match Dynarray.find_last arr with
    | None -> ()
    | Some prev when Id.compare (get_id prev) new_id < 0 -> ()
    | Some prev ->
        raise
          (Non_increasing_id
             (get_id prev |> Id.to_string, new_id |> Id.to_string))
  in
  Xml_parser.iter
    (fun el ->
      match el with
      | Raw.Node n ->
          gt_last_id Raw.Node.id n.id nodes;
          Dynarray.add_last nodes n
      | Raw.Way w ->
          gt_last_id Raw.Way.id w.id ways;
          Dynarray.add_last ways w
      | Raw.Relation r ->
          gt_last_id Raw.Relation.id r.id relations;
          Dynarray.add_last relations r)
    (Xml_parser.File Sys.argv.(1));
  let nodes_arr = Dynarray.to_array nodes in
  let ways_arr = Dynarray.to_array ways in
  let relations_arr = Dynarray.to_array relations in
  let find_opt get_id arr target =
    binary_search
      (fun target other -> Id.compare target (get_id other))
      target arr
  in
  let print_way_opt w_id =
    match find_opt Raw.Way.id ways_arr (Id.way_exn w_id) with
    | Some way_idx -> Format.printf "%a@." Raw.Way.pp ways_arr.(way_idx)
    | _ -> ()
  in
  print_endline (Array.length ways_arr |> string_of_int);
  print_way_opt 1881406;
  print_way_opt 3993043;
  print_way_opt 15387748;
  print_way_opt 484434208;
  print_endline
    ((nodes_arr, ways_arr, relations_arr)
    |> Obj.repr |> Obj.reachable_words |> string_of_int)

(** TODO if actually going to have some sort of cli tool type thing in here,
    need to catch Parse_error exceptions and print a nice message properly*)
