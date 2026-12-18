(** Pure domain types and logic for Personal Access Tokens ([exlab_pat_...]). *)

open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type scope = Read | Read_write [@@deriving show, eq]

let string_of_scope = function Read -> "read" | Read_write -> "read_write"

let scope_of_string s =
  match String.lowercase_ascii (String.trim s) with
  | "read" -> Ok Read
  | "read_write" -> Ok Read_write
  | other -> Error ("Unknown token scope: " ^ other)

let yojson_of_scope sc = `String (string_of_scope sc)

let scope_of_yojson = function
  | `String s -> (
      match scope_of_string s with Ok sc -> sc | Error msg -> failwith msg)
  | _ -> failwith "Expected a JSON string for scope"

type t = {
  id : int;
  uid : string;
  user_id : int;
  name : string;
  token_prefix : string;
  token_hash : string;
  scopes : scope list;
  expires_at : float option; [@yojson.option]
  last_used_at : float option; [@yojson.option]
  revoked_at : float option; [@yojson.option]
  created_at : float;
}
[@@deriving yojson, show, eq]

let token_prefix_tag = "exlab_pat_"
let default_expires_in_days = 90
let max_expires_in_days = 365
let display_prefix_len = 16
let max_name_len = 120
let hash_token raw = Digestif.SHA256.(digest_string raw |> to_hex)

let generate ~random_bytes =
  if String.length random_bytes <> 32 then
    Error "Token generation requires exactly 32 random bytes"
  else
    let encoded =
      Base64.encode_exn ~pad:false ~alphabet:Base64.uri_safe_alphabet
        random_bytes
    in
    let plaintext = token_prefix_tag ^ encoded in
    let token_prefix =
      String.sub plaintext 0 (min display_prefix_len (String.length plaintext))
    in
    let token_hash = hash_token plaintext in
    Ok (plaintext, token_prefix, token_hash)

let parse_bearer_header = function
  | None -> `Missing
  | Some raw -> (
      let trimmed = String.trim raw in
      match String.index_opt trimmed ' ' with
      | None -> `Malformed
      | Some idx ->
          let scheme = String.sub trimmed 0 idx |> String.lowercase_ascii in
          let rest =
            String.sub trimmed (idx + 1) (String.length trimmed - idx - 1)
            |> String.trim
          in
          if scheme = "bearer" && rest <> "" then `Bearer rest else `Malformed)

let validate_scopes = function
  | None -> Ok [ Read ]
  | Some [] -> Error "At least one token scope must be specified"
  | Some raw_scopes ->
      let rec loop acc = function
        | [] -> Ok (List.rev acc)
        | s :: rest -> (
            match scope_of_string s with
            | Error msg -> Error msg
            | Ok sc ->
                let next_acc = if List.mem sc acc then acc else sc :: acc in
                loop next_acc rest)
      in
      loop [] raw_scopes

let validate_create ~name ~scopes ~expires_in_days ~now =
  let trimmed_name = String.trim name in
  if trimmed_name = "" then Error "Token name is required"
  else if String.length trimmed_name > max_name_len then
    Error
      (Printf.sprintf "Token name must be at most %d characters" max_name_len)
  else
    match validate_scopes scopes with
    | Error msg -> Error msg
    | Ok parsed_scopes ->
        let days =
          Option.value ~default:default_expires_in_days expires_in_days
        in
        if days <= 0 then Error "expires_in_days must be a positive integer"
        else if days > max_expires_in_days then
          Error
            (Printf.sprintf "expires_in_days must be at most %d"
               max_expires_in_days)
        else
          let expires_at = Some (now +. (float_of_int days *. 86400.0)) in
          Ok (trimmed_name, parsed_scopes, expires_at)

let is_active ~now ~revoked_at ~expires_at =
  match revoked_at with
  | Some _ -> false
  | None -> ( match expires_at with None -> true | Some exp -> exp > now)

let allows_http_method scopes meth =
  let upper = String.uppercase_ascii (String.trim meth) in
  if List.mem Read_write scopes then true
  else if List.mem Read scopes then
    upper = "GET" || upper = "HEAD" || upper = "OPTIONS"
  else false
