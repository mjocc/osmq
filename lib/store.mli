(** Stores a set of nodes, ways, and relations, parsed from a given source.*)

type t

exception Duplicate_ids of string

val load : ?keep:(Raw.element -> bool) -> Xml_parser.source -> t
(** Creates a store by parsing from the given source, optionally only keeping
    the elements specified by [keep]. Ensures that the IDs stored are not
    duplicates and are sorted (which most OSM XML formats provide anyway.)

    @raise Xml_parser.Parse_error if there is a problem with parsing the source.*)

val find_node_opt : Id.node_id -> t -> Raw.Node.t option
val find_way_opt : Id.way_id -> t -> Raw.Way.t option
val find_relation_opt : Id.relation_id -> t -> Raw.Relation.t option

val fold_nodes : ('acc -> Raw.Node.t -> 'acc) -> 'acc -> t -> 'acc
(** Visits nodes in ascending ID order.*)

val fold_ways : ('acc -> Raw.Way.t -> 'acc) -> 'acc -> t -> 'acc
(** Visits ways in ascending ID order.*)

val fold_relations : ('acc -> Raw.Relation.t -> 'acc) -> 'acc -> t -> 'acc
(** Visits relations in ascending ID order.*)

val show : t -> string
val pp : Format.formatter -> t -> unit
