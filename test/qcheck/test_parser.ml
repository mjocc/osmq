open Osmq

(* TODO maybe add cheeky tests for of_rfc3339 (to_rfc3339 t) equals t and similar for Id since will need to have genreator for them anyway (although
need some way to make sure that timestamps are generated in a reasonable
range, probably just constrain to reasonable values for OSM)*)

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

let to_string els =
  let convert_raw_el = function
    | Raw.Node n -> Node n
    | Raw.Way w -> Way w
    | Raw.Relation r -> Relation r
  in
  let buf = Buffer.create 1028 in
  let o = Xmlm.make_output ~indent:(Some 2) (`Buffer buf) in
  Xmlm.output o (`Dtd None);
  Xmlm.output o (`El_start (tag "osm" [ ("version", "0.6") ]));
  (* TODO maybe do somethign better with this bounds thing? - probably should
  have actual attributes and maybe also randomly be enabled and disabled*)
  Xmlm.output o (`El_start (tag "bounds" []));
  Xmlm.output o `El_end;
  List.iter (fun el -> Xmlm.output_tree frag o el) (List.map convert_raw_el els);
  Xmlm.output o `El_end;
  Buffer.contents buf

let gen_node = 
  let open Qcheck2.Gen in
  let+ id = 

(* type date = { year : int; month : int; day : int }

let to_string d = Printf.sprintf "%d-%02d-%02d" d.year d.month d.day

let of_string s =
  Scanf.sscanf s "%4d-%2d-%2d%!" (fun year month day -> { year; month; day })

let gen_date =
  let open QCheck2.Gen in
  let+ year = int_range 1 9999
  and+ month = int_range 1 12
  and+ day = int_range 1 28 in
  { year; month; day }

let round_trip =
  QCheck2.Test.make ~name:"date round trip" ~count:1000 ~print:to_string
    gen_date (fun d -> of_string (to_string d) = d)

let () = QCheck_base_runner.run_tests_main [ round_trip ] *)
