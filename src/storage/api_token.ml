(** Database operations for revocable Personal Access Tokens ([api_tokens]). *)

open Lwt_result.Syntax
open Caqti_request.Infix
open Caqti_type.Std
module Core = Exlab_core

let select_fields =
  "id, uid, user_id, name, token_prefix, token_hash, scopes::text, expires_at, \
   last_used_at, revoked_at, created_at"

let encode_scopes scopes =
  `List (List.map Core.Api_token.yojson_of_scope scopes)
  |> Yojson.Safe.to_string

let decode_scopes scopes_str =
  try
    match Yojson.Safe.from_string scopes_str with
    | `List items ->
        let rec loop acc = function
          | [] -> Ok (List.rev acc)
          | `String s :: rest -> (
              match Core.Api_token.scope_of_string s with
              | Ok sc -> loop (sc :: acc) rest
              | Error e -> Error e)
          | _ -> Error "Invalid scope entry in api_tokens.scopes"
        in
        loop [] items
    | _ -> Error "Expected JSON array in api_tokens.scopes"
  with exn ->
    Error ("Failed to parse api_tokens.scopes JSON: " ^ Printexc.to_string exn)

let token_t =
  let encode (t : Core.Api_token.t) =
    Ok
      ( (t.id, t.uid, t.user_id, t.name, t.token_prefix, t.token_hash),
        ( encode_scopes t.scopes,
          t.expires_at,
          t.last_used_at,
          t.revoked_at,
          t.created_at ) )
  in
  let decode
      ( (id, uid, user_id, name, token_prefix, token_hash),
        (scopes_str, expires_at, last_used_at, revoked_at, created_at) ) =
    match decode_scopes scopes_str with
    | Error msg -> Error msg
    | Ok scopes ->
        Ok
          ({
             id;
             uid;
             user_id;
             name;
             token_prefix;
             token_hash;
             scopes;
             expires_at;
             last_used_at;
             revoked_at;
             created_at;
           }
            : Core.Api_token.t)
  in
  Caqti_type.custom ~encode ~decode
    (t2
       (t6 int string int string string string)
       (t5 string (option float) (option float) (option float) float))

let insert_query =
  (t2 (t5 string int string string string) (t3 string (option float) float)
  ->! token_t)
    (Printf.sprintf
       "INSERT INTO api_tokens (uid, user_id, name, token_prefix, token_hash, \
        scopes, expires_at, created_at)\n\
        VALUES (?, ?, ?, ?, ?, ?::jsonb, ?, ?)\n\
        RETURNING %s"
       select_fields)

let find_with_user_by_hash_query =
  (string ->? t2 token_t string)
    "SELECT t.id, t.uid, t.user_id, t.name, t.token_prefix, t.token_hash, \
     t.scopes::text, t.expires_at, t.last_used_at, t.revoked_at, t.created_at, \
     u.role\n\
     FROM api_tokens t\n\
     JOIN users u ON u.id = t.user_id\n\
     WHERE t.token_hash = ?"

let list_by_user_query =
  (int ->* token_t)
    (Printf.sprintf
       "SELECT %s FROM api_tokens WHERE user_id = ? ORDER BY created_at DESC"
       select_fields)

let get_by_uid_query =
  (string ->? token_t)
    (Printf.sprintf "SELECT %s FROM api_tokens WHERE uid = ?" select_fields)

let revoke_query =
  (t2 float int ->. unit)
    "UPDATE api_tokens SET revoked_at = COALESCE(revoked_at, ?) WHERE id = ?"

let touch_last_used_query =
  (t2 float int ->. unit) "UPDATE api_tokens SET last_used_at = ? WHERE id = ?"

let create ~user_id ~name ~token_prefix ~token_hash ~scopes ~expires_at ~now =
  let uid = Utils.make_uuid () in
  let scopes_json = encode_scopes scopes in
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.find insert_query
        ( (uid, user_id, name, token_prefix, token_hash),
          (scopes_json, expires_at, now) ))

let find_by_hash_with_role token_hash =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* row_opt = Conn.find_opt find_with_user_by_hash_query token_hash in
      match row_opt with
      | None -> Lwt_result.return None
      | Some (token, role_str) -> (
          match Core.User.role_of_string role_str with
          | Ok role -> Lwt_result.return (Some (token, role))
          | Error _ -> Lwt_result.return None))

let list_by_user user_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.collect_list list_by_user_query user_id)

let get_by_uid uid =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.find_opt get_by_uid_query uid)

let revoke ~id ~now =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.exec revoke_query (now, id))

let touch_last_used ~id ~now =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.exec touch_last_used_query (now, id))
