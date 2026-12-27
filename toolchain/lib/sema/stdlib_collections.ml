open Sigma_common

let module_key = "<stdlib:collections>"

let candidate_paths =
  [ "stdlib/collections.sgm"; "../stdlib/collections.sgm"; "../../stdlib/collections.sgm" ]

let read_file_opt path =
  if Sys.file_exists path then
    try
      let ic = open_in_bin path in
      let len = in_channel_length ic in
      let s = really_input_string ic len in
      close_in ic;
      Some s
    with _ -> None
  else None

let get_source () : Source.t =
  let content =
    match List.find_map read_file_opt candidate_paths with
    | Some s -> s
    | None -> ""
  in
  Source.of_string ~filename:module_key ~content
