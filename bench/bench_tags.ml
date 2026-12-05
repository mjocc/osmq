(* open Bechamel
open Toolkit

let with_caret n =
  let pieces = List.init n string_of_int in
  (* setup: not timed *)
  Staged.stage (fun () -> List.fold_left ( ^ ) "" pieces)

let with_buffer n =
  let pieces = List.init n string_of_int in
  Staged.stage (fun () ->
      let b = Buffer.create 16 in
      List.iter (Buffer.add_string b) pieces;
      Buffer.contents b)

let tests =
  Test.make_grouped ~name:"concat"
    [
      Test.make_indexed ~name:"caret" ~args:[ 1; 10; 100 ] with_caret;
      Test.make_indexed ~name:"buffer" ~args:[ 1; 10; 100 ] with_buffer;
    ]

let () =
  let instances = Instance.[ monotonic_clock; minor_allocated ] in
  let cfg = Benchmark.cfg ~limit:2000 ~quota:(Time.second 0.5) () in
  let raw = Benchmark.all cfg instances tests in
  let ols =
    Analyze.ols ~bootstrap:0 ~r_square:true ~predictors:[| Measure.run |]
  in
  let results =
    Analyze.merge ols instances
      (List.map (fun i -> Analyze.all ols i raw) instances)
  in
  Hashtbl.iter
    (fun measure per_test ->
      Hashtbl.iter
        (fun name est ->
          Format.printf "%-20s %-20s %a@." measure name Analyze.OLS.pp est)
        per_test)
    results *)
