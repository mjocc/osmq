type t = { keys : string array; values : string array }
(* TODO: could actually change this again to be one array like [|k1 k2 k3 v1 v2 v3|] -- 
don't do until index built then can microbenchmark them*)

exception
  Duplicate_key of { key : string; old_value : string; new_value : string }

let empty = { keys = [||]; values = [||] }

let of_list = function
  | [] -> empty
  (* return the shared single empty object for memory efficiency *)
  | xs ->
      let xs_arr = Array.of_list xs in
      Array.stable_sort (fun (k1, _) (k2, _) -> String.compare k1 k2) xs_arr;
      let len = Array.length xs_arr in
      (* verify that there are no duplicate keys by checking neighbouring keys
in the sorted array*)
      for i = 0 to len - 2 do
        if String.equal (fst xs_arr.(i)) (fst xs_arr.(i + 1)) then
          raise
            (Duplicate_key
               {
                 key = fst xs_arr.(i);
                 old_value = snd xs_arr.(i);
                 new_value = snd xs_arr.(i + 1);
               })
      done;
      {
        keys = Array.init len (fun i -> fst xs_arr.(i));
        values = Array.init len (fun i -> snd xs_arr.(i));
      }

let mem k t = Array.exists (String.equal k) t.keys

(* as efficient as binary search here pretty much since usually
only has ~5 elements *)
let find_opt k t =
  t.keys
  |> Array.find_index (String.equal k)
  |> Option.map (fun i -> t.values.(i))

let to_list t = Array.map2 (fun k v -> (k, v)) t.keys t.values |> Array.to_list

let equal t1 t2 =
  Array.equal String.equal t1.keys t2.keys
  && Array.equal String.equal t1.values t2.values

let is_empty t = equal empty t
let pp_pair ppf (x, y) = Format.fprintf ppf "%s=%S" x y

let pp ppf x =
  Format.fprintf ppf "Tags.t [@[<hov 2>%a@]]"
    (Format.pp_print_list
       ~pp_sep:(fun ppf () -> Format.fprintf ppf "@;<2 0>")
       pp_pair)
    (to_list x)
