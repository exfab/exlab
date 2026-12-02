(** Handling for the System Settings table. *)

open Exlab_core.Types
open Lwt_result.Syntax
open Caqti_request.Infix
open Caqti_type.Std

(* Helpers *)

let select_fields = "id, key, value, description, updated_at"

let setting_t =
  let encode (s : system_setting) =
    let value_str = Yojson.Safe.to_string s.value in
    Ok (s.id, s.key, value_str, s.description, s.updated_at)
  in
  let decode (id, key, value_str, description, updated_at) =
    let value = Yojson.Safe.from_string value_str in
    Ok ({ id; key; value; description; updated_at } : system_setting)
  in
  let rep = t5 int string string (option string) float in
  Caqti_type.custom ~encode ~decode rep

(* SQL Queries *)

let get_by_key_query =
  (string ->? setting_t)
    (Printf.sprintf "SELECT %s FROM system_settings WHERE key = ?" select_fields)

let upsert_query =
  (t3 string string (option string) ->! setting_t)
    (Printf.sprintf
       "INSERT INTO system_settings (key, value, description) VALUES (?, \
        ?::jsonb, ?) ON CONFLICT (key) DO UPDATE SET value = EXCLUDED.value, \
        description = COALESCE(EXCLUDED.description, \
        system_settings.description) RETURNING %s"
       select_fields)

(* OCaml Functions *)

(** [get_by_key key] retrieves a system setting by its key. *)
let get_by_key key =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* row = Conn.find_opt get_by_key_query key in
      Lwt_result.return row)

(** [upsert ~key ~value ?description ()] creates or updates a system setting. *)
let upsert ~key ~value ?description () =
  let value_str = Yojson.Safe.to_string value in
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* row = Conn.find upsert_query (key, value_str, description) in
      Lwt_result.return row)

type metadata_scope = Project_metadata | Community_metadata

let project_metadata_usage_query =
  (unit ->* t2 string int)
    "SELECT k::text, COUNT(*)::int FROM projects, LATERAL \
     jsonb_object_keys(metadata) AS k WHERE metadata IS NOT NULL AND \
     jsonb_typeof(metadata) = 'object' GROUP BY k ORDER BY k ASC"

let community_metadata_usage_query =
  (unit ->* t2 string int)
    "SELECT k::text, COUNT(*)::int FROM communities, LATERAL \
     jsonb_object_keys(metadata) AS k WHERE metadata IS NOT NULL AND \
     jsonb_typeof(metadata) = 'object' GROUP BY k ORDER BY k ASC"

let drop_project_metadata_key_query =
  (t2 string string ->! int)
    "WITH updated AS (UPDATE projects SET metadata = NULLIF(metadata - ?, \
     '{}'::jsonb) WHERE metadata IS NOT NULL AND jsonb_typeof(metadata) = \
     'object' AND jsonb_exists(metadata, ?) RETURNING id) SELECT COUNT(*)::int \
     FROM updated"

let drop_community_metadata_key_query =
  (t2 string string ->! int)
    "WITH updated AS (UPDATE communities SET metadata = NULLIF(metadata - ?, \
     '{}'::jsonb) WHERE metadata IS NOT NULL AND jsonb_typeof(metadata) = \
     'object' AND jsonb_exists(metadata, ?) RETURNING id) SELECT COUNT(*)::int \
     FROM updated"

let list_metadata_key_usage scope =
  let query =
    match scope with
    | Project_metadata -> project_metadata_usage_query
    | Community_metadata -> community_metadata_usage_query
  in
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.collect_list query ())

let drop_metadata_key ~scope ~key =
  let drop_query, template_setting_key =
    match scope with
    | Project_metadata ->
        (drop_project_metadata_key_query, "project_metadata_template")
    | Community_metadata ->
        (drop_community_metadata_key_query, "community_metadata_template")
  in
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* updated_count = Conn.find drop_query (key, key) in
      let* tmpl_opt = Conn.find_opt get_by_key_query template_setting_key in
      let* () =
        match tmpl_opt with
        | Some { value = `List items; description; _ } ->
            let filtered =
              List.filter
                (function
                  | `Assoc fields -> (
                      match List.assoc_opt "key" fields with
                      | Some (`String k) -> not (String.equal k key)
                      | _ -> true)
                  | _ -> true)
                items
            in
            if List.length filtered = List.length items then
              Lwt_result.return ()
            else
              let new_val = Yojson.Safe.to_string (`List filtered) in
              let* _ =
                Conn.find upsert_query
                  (template_setting_key, new_val, description)
              in
              Lwt_result.return ()
        | _ -> Lwt_result.return ()
      in
      Lwt_result.return updated_count)
