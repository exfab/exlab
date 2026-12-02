(** * This module defines the API routes for managing System Settings. *)

module Storage = Exlab_storage
module Core = Exlab_core
open Lwt_result.Syntax

let protected_secret_keys = [ "storage_connections" ]

(** Handles `GET /api/v1/settings/:key`. Retrieves a specific setting by its
    key. *)
let get_setting_handler request =
  let key = Dream.param request "key" in
  let result =
    if List.mem key protected_secret_keys then
      Lwt_result.fail
        (`Forbidden "Protected setting cannot be read via generic settings API")
    else
      let* setting_opt = Storage.Setting.get_by_key key in
      match setting_opt with
      | Some setting -> Lwt_result.return setting.value
      | None -> Lwt_result.fail (`Not_Found ("Setting not found: " ^ key))
  in
  Api_utils.handle_response ~serializer:Core.Types.yojson_of_json result

(** Handles `PUT /api/v1/settings/:key`. Creates or updates a setting. Requires
    Admin or Lab Manager role. *)
let update_setting_handler request =
  let key = Dream.param request "key" in
  let result =
    let* req =
      Api_utils.parse_body_json Api_types.Setting.update_of_yojson request
    in
    let* _ =
      Storage.Setting.upsert ~key ~value:req.value ?description:req.description
        ()
    in
    Lwt_result.return ()
  in
  Api_utils.handle_unit_result result

let parse_metadata_scope raw =
  match String.lowercase_ascii (String.trim raw) with
  | "project" | "projects" -> Ok ("project", Storage.Setting.Project_metadata)
  | "community" | "communities" ->
      Ok ("community", Storage.Setting.Community_metadata)
  | _ -> Error "Invalid metadata scope. Expected 'project' or 'community'."

let get_metadata_key_usage_handler request =
  let result =
    let raw_scope =
      Option.value ~default:"project"
        (Api_utils.get_query_option request "scope")
    in
    let* scope_label, scope =
      match parse_metadata_scope raw_scope with
      | Ok pair -> Lwt_result.return pair
      | Error msg -> Lwt_result.fail (`Bad_Request msg)
    in
    let* rows = Storage.Setting.list_metadata_key_usage scope in
    let keys =
      List.map
        (fun (key, affected_count) -> Api_types.Setting.{ key; affected_count })
        rows
    in
    Lwt_result.return Api_types.Setting.{ scope = scope_label; keys }
  in
  Api_utils.handle_response
    ~serializer:Api_types.Setting.yojson_of_metadata_key_usage_response result

let drop_metadata_key_handler request =
  let result =
    let* req =
      Api_utils.parse_body_json
        Api_types.Setting.metadata_key_drop_request_of_yojson request
    in
    let* scope_label, scope =
      match parse_metadata_scope req.scope with
      | Ok pair -> Lwt_result.return pair
      | Error msg -> Lwt_result.fail (`Bad_Request msg)
    in
    let* clean_key =
      match Core.String_utils.non_empty req.key with
      | Some k -> Lwt_result.return k
      | None -> Lwt_result.fail (`Bad_Request "Metadata key cannot be empty.")
    in
    let clean_confirm = String.trim req.confirm_key in
    let* () =
      if String.equal clean_key clean_confirm then Lwt_result.return ()
      else
        Lwt_result.fail
          (`Bad_Request
             "Confirmation key does not match the metadata key being dropped.")
    in
    let* updated_count =
      Storage.Setting.drop_metadata_key ~scope ~key:clean_key
    in
    Lwt_result.return
      Api_types.Setting.{ scope = scope_label; key = clean_key; updated_count }
  in
  Api_utils.handle_response
    ~serializer:Api_types.Setting.yojson_of_metadata_key_drop_response result

let routes =
  [
    Dream.get "/api/v1/settings/:key" get_setting_handler;
    Dream.put "/api/v1/settings/:key"
      (Auth.role_required
         [ Core.Types.Admin; Core.Types.Lab_manager ]
         update_setting_handler);
    Dream.get "/api/v1/admin/metadata-keys/usage"
      (Auth.role_required [ Core.Types.Admin ] get_metadata_key_usage_handler);
    Dream.post "/api/v1/admin/metadata-keys/drop"
      (Auth.role_required [ Core.Types.Admin ] drop_metadata_key_handler);
  ]
