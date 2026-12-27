open Sigma_common

let io_sgm_source =
  {|# Sigma Standard Library — Input/Output (io)
pub fn read_line(): str {
    return __READ_LINE();
}

pub fn read_block(): str {
    return __READ_BLOCK();
}
|}

let module_key = "<stdlib:io>"

let get_source () : Source.t = Source.of_string ~filename:module_key ~content:io_sgm_source

let is_builtin_io_fn = function
  | "print" | "println" | "input" | "prompt" -> true
  | _ -> false
