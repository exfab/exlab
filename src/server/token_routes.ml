(** API routes for managing revocable Personal Access Tokens ([/api/v1/tokens]).
*)

module Storage = Exlab_storage
module Core = Exlab_core
open Lwt_result.Syntax

let generate_random_bytes_32 () =
  let ic = open_in_bin "/dev/urandom" in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic 32)

(** Handles `POST /api/v1/tokens`. *)
let create_token_handler request =
  let result =
    let* user_id, _role = Auth.get_session_user request in
    let* req =
      Api_utils.parse_body_json Api_types.ApiToken.create_of_yojson request
    in
    let now = Unix.time () in
    let* name, scopes, expires_at =
      match
        Core.Api_token.validate_create ~name:req.name ~scopes:req.scopes
          ~expires_in_days:req.expires_in_days ~now
      with
      | Ok v -> Lwt_result.return v
      | Error msg -> Lwt_result.fail (`Bad_Request msg)
    in
    let random_bytes = generate_random_bytes_32 () in
    let* plaintext_token, token_prefix, token_hash =
      match Core.Api_token.generate ~random_bytes with
      | Ok v -> Lwt_result.return v
      | Error msg -> Lwt_result.fail (`Internal_Server_Error msg)
    in
    let* created =
      Storage.Api_token.create ~user_id ~name ~token_prefix ~token_hash ~scopes
        ~expires_at ~now
    in
    Lwt_result.return
      (Api_types.ApiToken.to_created_response ~plaintext_token created)
  in
  Api_utils.handle_response ~status:`Created
    ~serializer:Api_types.ApiToken.yojson_of_created_response result

(** Handles `GET /api/v1/tokens`. *)
let list_tokens_handler request =
  let result =
    let* user_id, _role = Auth.get_session_user request in
    let* tokens = Storage.Api_token.list_by_user user_id in
    let safe = List.map Api_types.ApiToken.to_safe_token tokens in
    Lwt_result.return
      { Api_types.ApiToken.data = safe; count = List.length safe }
  in
  Api_utils.handle_response
    ~serializer:Api_types.ApiToken.yojson_of_list_response result

(** Handles `DELETE /api/v1/tokens/:uid`. *)
let revoke_token_handler request =
  let uid = Dream.param request "uid" in
  let result =
    let* user_id, user_role = Auth.get_session_user request in
    let* token_opt = Storage.Api_token.get_by_uid uid in
    match token_opt with
    | None -> Lwt_result.fail (`Not_Found "API token not found")
    | Some token ->
        if token.user_id <> user_id && user_role <> Core.Types.Admin then
          Lwt_result.fail
            (`Forbidden "You do not have permission to revoke this token")
        else Storage.Api_token.revoke ~id:token.id ~now:(Unix.time ())
  in
  Api_utils.handle_unit_result result

let routes =
  [
    Dream.get "/api/v1/tokens" list_tokens_handler;
    Dream.post "/api/v1/tokens" (Auth.session_required create_token_handler);
    Dream.delete "/api/v1/tokens/:uid" revoke_token_handler;
  ]
