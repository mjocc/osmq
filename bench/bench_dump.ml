(** Benchmark to test that loading/parsing of OSM file gives same result
    before/after optimisations. It is intended you run this piped straight into
    `shasum` or similar.*)

open Osmq

let () =
  if Array.length Sys.argv <= 1 then
    failwith "need to pass an arguments: filename to read from";
  let filename = Sys.argv.(1) in
  Xml_parser.iter
    (fun e -> Format.printf "%a@." Raw.pp_element e)
    (Xml_parser.File filename)
