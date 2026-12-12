let pp_option pp ppf = function
  | None -> Format.pp_print_string ppf "None"
  | Some x -> Format.fprintf ppf "Some %a" pp x

(** [print_outcome ~label pp f] prints [label: f ()] using [pp] if [f ()]
    doesn't throw, or prints the exception if it does*)
let print_outcome ?label pp f =
  let print pp v =
    match label with
    | None -> Format.printf "@[<v>%a@]@." pp v
    | Some l -> Format.printf "@[<v 2>%s:@,%a@]@." l pp v
  in
  match f () with
  | v -> print pp v
  | exception e -> print Format.pp_print_string (Printexc.to_string e)
