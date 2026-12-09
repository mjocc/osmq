open Osmq
open Test_util

let pp_option pp ppf = function
  | None -> Format.pp_print_string ppf "None"
  | Some x -> Format.fprintf ppf "Some %a" pp x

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
    (fun tags_list ->
      match Tags.of_list tags_list with
      | tags -> Format.printf "%a@." Tags.pp tags
      | exception Tags.Duplicate_key { key; old_value; new_value } ->
          Format.printf "duplicate key on tag, contains both %s=%S and %s=%S@."
            key old_value key new_value
      | exception e -> print_endline (Printexc.to_string e))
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
    duplicate key on tag, contains both k1="v1" and k1="v2"
    duplicate key on tag, contains both k1="v1" and k1="v1"
    duplicate key on tag, contains both k1="v2" and k1="v1"
    |}]
