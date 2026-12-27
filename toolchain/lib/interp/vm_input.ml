open Sigma_common
open Sigma_sema
open Vm_math
open Vm_state
open Vm_format

let strip_cr (s : string) : string =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let read_next_line (st : state) : (string, string) result =
  match st.stdin_lines with
  | Some (line :: rest) ->
    st.stdin_lines <- Some rest;
    Ok (strip_cr line)
  | Some [] -> Error "Runtime error: unexpected end of input (EOF) while reading from stdin"
  | None ->
    (try
       flush stdout;
       Ok (strip_cr (input_line stdin))
     with End_of_file ->
       Error "Runtime error: unexpected end of input (EOF) while reading from stdin")

let read_block (st : state) : (string, string) result =
  match st.stdin_lines with
  | Some lines ->
    st.stdin_lines <- Some [];
    Ok (String.concat "\n" (List.map strip_cr lines))
  | None ->
    flush stdout;
    let buf = Buffer.create 128 in
    (try
       while true do
         Buffer.add_char buf (input_char stdin)
       done;
       Ok ""
     with End_of_file ->
       Ok (Buffer.contents buf))

let is_strict_base10_int (s : string) : bool =
  let len = String.length s in
  if len = 0 then false
  else
    let start = if s.[0] = '+' || s.[0] = '-' then 1 else 0 in
    if start >= len then false
    else
      let rec check i =
        if i >= len then true
        else if s.[i] >= '0' && s.[i] <= '9' then check (i + 1)
        else false
      in
      check start

let parse_prim_value (ty : Ty.t) (raw : string) : (value, string) result =
  match ty with
  | Ty.Int ->
    let s = String.trim raw in
    if is_strict_base10_int s then
      match Int64.of_string_opt s with
      | Some n -> Ok (VInt n)
      | None -> Error (Printf.sprintf "Runtime error: failed to parse %S as 'int'" raw)
    else Error (Printf.sprintf "Runtime error: failed to parse %S as 'int'" raw)
  | Ty.Float ->
    let s = String.trim raw in
    if s = "" then Error (Printf.sprintf "Runtime error: failed to parse %S as 'float'" raw)
    else
      (match Float.of_string_opt s with
       | Some f when not (Float.is_nan f || Float.is_infinite f) -> Ok (VFloat (round_f32 f))
       | _ -> Error (Printf.sprintf "Runtime error: failed to parse %S as 'float'" raw))
  | Ty.Double ->
    let s = String.trim raw in
    if s = "" then Error (Printf.sprintf "Runtime error: failed to parse %S as 'double'" raw)
    else
      (match Float.of_string_opt s with
       | Some d when not (Float.is_nan d || Float.is_infinite d) -> Ok (VDouble d)
       | _ -> Error (Printf.sprintf "Runtime error: failed to parse %S as 'double'" raw))
  | Ty.Decimal ->
    let s = String.trim raw in
    let s_clean =
      if String.length s > 1 && s.[0] = '+' then String.sub s 1 (String.length s - 1) else s
    in
    (match Decimal.of_string_opt s_clean with
     | Some m -> Ok (VDecimal m)
     | None -> Error (Printf.sprintf "Runtime error: failed to parse %S as 'decimal'" raw))
  | Ty.Bool ->
    (match String.trim raw with
     | "true" -> Ok (VBool true)
     | "false" -> Ok (VBool false)
     | _ -> Error (Printf.sprintf "Runtime error: failed to parse %S as 'bool' (expected 'true' or 'false')" raw))
  | Ty.Char ->
    if utf8_code_point_len raw = 1 then Ok (VChar raw)
    else
      let trimmed = String.trim raw in
      if utf8_code_point_len trimmed = 1 then Ok (VChar trimmed)
      else Error (Printf.sprintf "Runtime error: failed to parse %S as 'char' (expected a single character)" raw)
  | Ty.String -> Ok (VString raw)
  | Ty.Tuple _ | Ty.Array _ | Ty.DynArray _ | Ty.User _ | Ty.WildcardUser _ | Ty.Fun _ | Ty.Object | Ty.Nullable _ | Ty.Null | Ty.Void ->
    Error "Runtime error: composite types are not supported in primitive input parsing"

let split_whitespace_tokens (s : string) : string list =
  let len = String.length s in
  let is_ws c = c = ' ' || c = '\t' in
  let rec skip_ws i = if i < len && is_ws s.[i] then skip_ws (i + 1) else i in
  let rec take_word i = if i < len && not (is_ws s.[i]) then take_word (i + 1) else i in
  let rec loop i acc =
    let start = skip_ws i in
    if start >= len then List.rev acc
    else
      let stop = take_word start in
      loop stop (String.sub s start (stop - start) :: acc)
  in
  loop 0 []

let find_substring_from (haystack : string) (start_pos : int) (needle : string) : int option =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then Some start_pos
  else if start_pos + nlen > hlen then None
  else
    let rec loop i =
      if i + nlen > hlen then None
      else if String.sub haystack i nlen = needle then Some i
      else loop (i + 1)
    in
    loop start_pos

type mask_token =
  | MTokenLit of string
  | MTokenPh of int

let parse_mask_tokens (mask : string) (num_targets : int) : (mask_token list, string) result =
  let len = String.length mask in
  let rec scan i pos acc count has_auto has_pos prev_was_ph prev_end =
    if i >= len then
      if count = 0 then Error "Runtime error: input mask must contain at least one placeholder"
      else
        let acc = if i > pos then MTokenLit (String.sub mask pos (i - pos)) :: acc else acc in
        Ok (List.rev acc)
    else
      match mask.[i] with
      | '{' ->
        (match String.index_from_opt mask (i + 1) '}' with
         | None -> Error "Runtime error: unclosed '{' in input mask"
         | Some close_idx ->
           if prev_was_ph && i = prev_end then
             Error "Runtime error: adjacent placeholders in input mask require a literal delimiter"
           else
             let acc = if i > pos then MTokenLit (String.sub mask pos (i - pos)) :: acc else acc in
             let inner = String.sub mask (i + 1) (close_idx - i - 1) in
             if inner = "" then
               if has_pos then Error "Runtime error: cannot mix '{}' and '{0}' in input mask"
               else if count >= num_targets then Error "Runtime error: too many placeholders in input mask"
               else scan (close_idx + 1) (close_idx + 1) (MTokenPh count :: acc) (count + 1) true false true (close_idx + 1)
             else if has_auto then
               Error "Runtime error: cannot mix '{}' and '{0}' in input mask"
             else
               (match int_of_string_opt inner with
                | Some idx when idx >= 0 && idx < num_targets ->
                  scan (close_idx + 1) (close_idx + 1) (MTokenPh idx :: acc) (count + 1) false true true (close_idx + 1)
                | _ -> Error (Printf.sprintf "Runtime error: invalid placeholder '{%s}' in input mask" inner)))
      | '}' -> Error "Runtime error: unmatched '}' in input mask"
      | _ -> scan (i + 1) pos acc count has_auto has_pos false prev_end
  in
  scan 0 0 [] 0 false false false (-1)

let exec_input_pack (st : state) (mask_opt : string option) (targets : Ty.t list) : (value list, string) result =
  let n = List.length targets in
  let target_arr = Array.of_list targets in
  match read_next_line st with
  | Error msg -> Error msg
  | Ok line ->
    (match mask_opt with
     | None ->
       (match targets with
        | [ Ty.String ] -> Ok [ VString line ]
        | _ ->
          let toks = split_whitespace_tokens line in
          let actual_n = List.length toks in
          if actual_n <> n then
            Error
              (Printf.sprintf "Runtime error: input expected %d whitespace-separated values, found %d in %S"
                 n actual_n line)
          else
            let rec parse_all acc ty_l tok_l =
              match ty_l, tok_l with
              | [], [] -> Ok (List.rev acc)
              | ty :: rest_ty, tok :: rest_tok ->
                (match parse_prim_value ty tok with
                 | Error msg -> Error msg
                 | Ok v -> parse_all (v :: acc) rest_ty rest_tok)
              | _ -> Error "Runtime error: internal input token mismatch"
            in
            parse_all [] targets toks)
     | Some mask ->
       (match parse_mask_tokens mask n with
        | Error msg -> Error msg
        | Ok tokens ->
          let hlen = String.length line in
          let results = Array.make n None in
          let rec match_parts pos = function
            | [] ->
              if pos <> hlen then
                Error
                  (Printf.sprintf "Runtime error: unexpected trailing input %S after matching mask in %S"
                     (String.sub line pos (hlen - pos)) line)
              else
                let vals = Array.init n (fun i -> match results.(i) with Some v -> v | None -> VInt 0L) in
                Ok (Array.to_list vals)
            | MTokenLit lit :: rest ->
              let llen = String.length lit in
              if pos + llen <= hlen && String.sub line pos llen = lit then match_parts (pos + llen) rest
              else
                Error
                  (Printf.sprintf "Runtime error: input %S does not match mask delimiter %S at position %d"
                     line lit pos)
            | MTokenPh idx :: rest ->
              let ty = target_arr.(idx) in
              (match rest with
               | [] ->
                 let sub = String.sub line pos (hlen - pos) in
                 (match parse_prim_value ty sub with
                  | Error msg -> Error msg
                  | Ok v -> results.(idx) <- Some v; match_parts hlen [])
               | MTokenLit next_lit :: _ ->
                 (match find_substring_from line pos next_lit with
                  | None ->
                    Error (Printf.sprintf "Runtime error: input %S is missing mask delimiter %S" line next_lit)
                  | Some found_idx ->
                    let sub = String.sub line pos (found_idx - pos) in
                    (match parse_prim_value ty sub with
                     | Error msg -> Error msg
                     | Ok v -> results.(idx) <- Some v; match_parts found_idx rest))
               | MTokenPh _ :: _ -> Error "Runtime error: invalid adjacent mask placeholders")
          in
          match_parts 0 tokens))

let exec_op_input_pack (st : state) (out_buf : Buffer.t) ~has_prompt ~has_mask (targets : Ty.t list)
    : (unit, string) result =
  let mask_res =
    if has_mask then
      match st.stack with VString m :: rest -> st.stack <- rest; Ok (Some m) | _ -> Error "VM stack underflow on OP_INPUT_PACK mask"
    else Ok None
  in
  match mask_res with
  | Error m -> Error m
  | Ok mask_opt ->
    let prompt_res =
      if has_prompt then
        match st.stack with VString p :: rest -> st.stack <- rest; Ok (Some p) | _ -> Error "VM stack underflow on OP_INPUT_PACK prompt"
      else Ok None
    in
    match prompt_res with
    | Error m -> Error m
    | Ok prompt_opt ->
      (match prompt_opt with Some p -> emit_output st out_buf p | None -> ());
      (match exec_input_pack st mask_opt targets with
       | Error m -> Error m
       | Ok vals -> List.iter (fun v -> st.stack <- v :: st.stack) vals; Ok ())
