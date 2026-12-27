let normalize_path (p : string) : string =
  let abs = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p in
  let parts = String.split_on_char '/' abs in
  let rec walk acc = function
    | [] -> List.rev acc
    | "" :: rest when acc <> [] -> walk acc rest
    | "." :: rest -> walk acc rest
    | ".." :: rest -> (match acc with _ :: tl when tl <> [] -> walk tl rest | _ -> walk acc rest)
    | seg :: rest -> walk (seg :: acc) rest
  in
  let res = String.concat "/" (walk [] parts) in
  if String.length res = 0 || res.[0] <> '/' then "/" ^ res else res

let find_project_root (start_dir : string) : string =
  let rec up dir depth =
    if depth <= 0 then start_dir
    else if Sys.file_exists (Filename.concat dir "sigma.toml") then dir
    else
      let parent = Filename.dirname dir in
      if parent = dir then start_dir else up parent (depth - 1)
  in
  up start_dir 6

let resolve_module_path ~(from_file : string) ~(is_path : bool) (target : string) : string option =
  let from_dir =
    if from_file = "" || from_file = "<dummy>" then Sys.getcwd () else Filename.dirname from_file
  in
  let proj_root = find_project_root from_dir in
  let cand_name = if is_path then target else target ^ ".sgm" in
  let candidates =
    if is_path then
      [ Filename.concat from_dir cand_name; Filename.concat proj_root cand_name; cand_name ]
    else
      [
        Filename.concat from_dir cand_name;
        Filename.concat proj_root cand_name;
        cand_name;
        Filename.concat (Filename.concat proj_root ".sigma_modules") target;
        Filename.concat (Filename.concat from_dir ".sigma_modules") target;
      ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> Some (normalize_path p)
  | None -> None

let stdlib_source_opt ~(is_path : bool) (target : string) : (string * Sigma_common.Source.t) option =
  if is_path then None
  else
    match target with
    | "io" -> Some (Stdlib_io.module_key, Stdlib_io.get_source ())
    | "math" -> Some (Stdlib_math.module_key, Stdlib_math.get_source ())
    | "complex" -> Some (Stdlib_complex.module_key, Stdlib_complex.get_source ())
    | "types" -> Some (Stdlib_types.module_key, Stdlib_types.get_source ())
    | "collections" -> Some (Stdlib_collections.module_key, Stdlib_collections.get_source ())
    | _ -> None
