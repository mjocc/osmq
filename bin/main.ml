open Osmq

type elements = {
  nodes : Raw.Node.t list;
  ways : Raw.Way.t list;
  relations : Raw.Relation.t list;
}
[@@deriving show]

let () =
  let exception Found of Raw.Way.t in
  match
    Xml_parser.iter
      (fun el ->
        match el with
        | Raw.Way w ->
            if
              Id.equal w.id (Id.way_exn 1881406)
              || Id.equal w.id (Id.way_exn 3993043)
              || Id.equal w.id (Id.way_exn 15387748)
            then raise_notrace (Found w)
        | _ -> ())
      (Xml_parser.File Sys.argv.(1))
  with
  | () -> failwith "test way not found"
  | exception Found w -> Format.printf "%a@." Raw.Way.pp w

(** TODO if actually going to have some sort of cli tool type thing in here,
    need to catch Parse_error exceptions and print a nice message properly*)
