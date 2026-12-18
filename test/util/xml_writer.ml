open Osmq

let tag name attrs : Xmlm.tag =
  (("", name), List.map (fun (k, v) -> (("", k), v)) attrs)

type element =
  | Node of Raw.Node.t
  | Way of Raw.Way.t
  | Relation of Raw.Relation.t
  | Nd of string (* string is the ref of the nd *)
  | Tag of (string * string) (* key * value *)
  | Member of (string * string * string)
(* type * ref * role *)

let header_of_element id ts =
  [ ("id", id) ]
  @
  match ts with
  | None -> []
  | Some ts -> [ ("timestamp", Timestamp.to_rfc3339 ts) ]

let children_of_tags tags =
  tags |> Tags.to_list |> List.map (fun tag -> Tag tag)

(** OSM doesn't use scientific notation, always just shows 7d.p., but OCaml's
    Float.to_string does use scientific notation for small values. We generate
    coordinates by dividing an integer by 1e7, not multiplying by 1e-7,
    otherwise you get float rounding errors.*)
let osm_float_to_string = Printf.sprintf "%.7f"

let frag = function
  | Node n ->
      `El
        ( tag "node"
            (header_of_element (Id.to_string n.id) n.timestamp
            @ [
                ("lat", osm_float_to_string n.latitude);
                ("lon", osm_float_to_string n.longitude);
              ]),
          children_of_tags n.tags )
  | Way w ->
      `El
        ( tag "way" (header_of_element (Id.to_string w.id) w.timestamp),
          (w.nodes |> List.map (fun ref -> Nd (Id.to_string ref)))
          @ children_of_tags w.tags )
  | Relation r ->
      `El
        ( tag "relation" (header_of_element (Id.to_string r.id) r.timestamp),
          (r.members
          |> List.map (fun mem ->
              let type_, ref =
                match mem.Raw.Relation.ref with
                | Node id -> ("node", Id.to_string id)
                | Way id -> ("way", Id.to_string id)
                | Relation id -> ("relation", Id.to_string id)
              in
              Member (type_, ref, Option.value ~default:"" mem.role)))
          @ children_of_tags r.tags )
  | Nd ref -> `El (tag "nd" [ ("ref", ref) ], [])
  | Tag (key, value) -> `El (tag "tag" [ ("k", key); ("v", value) ], [])
  | Member (type_, ref, role) ->
      `El (tag "member" [ ("type", type_); ("ref", ref); ("role", role) ], [])

let xml_of_elements ?(include_bounds = false) els =
  let convert_raw_el = function
    | Raw.Node n -> Node n
    | Raw.Way w -> Way w
    | Raw.Relation r -> Relation r
  in
  let buf = Buffer.create 1028 in
  let o = Xmlm.make_output ~indent:(Some 2) (`Buffer buf) in
  let output = Xmlm.output o in
  output (`Dtd None);
  output (`El_start (tag "osm" [ ("version", "0.6") ]));
  if include_bounds then (
    output (`El_start (tag "bounds" []));
    output `El_end);
  List.iter (fun el -> Xmlm.output_tree frag o el) (List.map convert_raw_el els);
  output `El_end;
  Buffer.contents buf

type xml_tree =
  | Tag of string * (string * string) list * xml_tree list
      (** name * attributes * children *)

let osm_doc xml_els =
  let frag (Tag (name, attrs, children)) = `El (tag name attrs, children) in
  let buf = Buffer.create 256 in
  let o = Xmlm.make_output ~indent:(Some 2) (`Buffer buf) in
  let output = Xmlm.output o in
  output (`Dtd None);
  output (`El_start (tag "osm" [ ("version", "0.6") ]));
  List.iter (fun xml_el -> Xmlm.output_tree frag o xml_el) xml_els;
  output `El_end;
  Buffer.contents buf
