module Core = Exlab_core
module Storage = Exlab_storage
open Lwt_result.Syntax

(* Auth utils *)
type auth_method =
  | Session
  | Pat of { token_id : int; scopes : Core.Api_token.scope list }

type auth_context = {
  user_id : int;
  user_role : Core.Types.user_role;
  auth_method : auth_method;
}

let auth_context_field : auth_context Dream.field =
  Dream.new_field ~name:"exlab.auth_context" ()

let auth_required handler request =
  let open Lwt.Syntax in
  match
    Core.Api_token.parse_bearer_header (Dream.header request "Authorization")
  with
  | `Bearer raw_token -> (
      let token_hash = Core.Api_token.hash_token raw_token in
      let* lookup = Storage.Api_token.find_by_hash_with_role token_hash in
      match lookup with
      | Ok (Some (token, user_role)) ->
          let now = Unix.time () in
          if
            not
              (Core.Api_token.is_active ~now ~revoked_at:token.revoked_at
                 ~expires_at:token.expires_at)
          then
            Api_utils.respond_with_error
              (`Unauthorized "API token is expired or revoked")
          else if
            not
              (Core.Api_token.allows_http_method token.scopes
                 (Dream.method_to_string (Dream.method_ request)))
          then
            Api_utils.respond_with_error
              (`Forbidden "Token scope does not allow write operations")
          else
            let should_touch =
              match token.last_used_at with
              | None -> true
              | Some prev -> now -. prev >= 60.0
            in
            let* () =
              if should_touch then
                let* _ = Storage.Api_token.touch_last_used ~id:token.id ~now in
                Lwt.return ()
              else Lwt.return ()
            in
            Dream.set_field request auth_context_field
              {
                user_id = token.user_id;
                user_role;
                auth_method = Pat { token_id = token.id; scopes = token.scopes };
              };
            handler request
      | Ok None ->
          Api_utils.respond_with_error (`Unauthorized "Invalid API token")
      | Error _ ->
          Api_utils.respond_with_error
            (`Internal_Server_Error "Failed to verify API token"))
  | `Malformed ->
      Api_utils.respond_with_error
        (`Unauthorized "Malformed Authorization header")
  | `Missing -> (
      match
        Option.bind (Dream.session_field request "user_id") int_of_string_opt
      with
      | None ->
          Api_utils.respond_with_error
            (`Unauthorized "You must be logged in to access this resource")
      | Some user_id ->
          (match
             Option.bind (Dream.session_field request "user_role") (fun r ->
                 Result.to_option (Core.User.role_of_string r))
           with
          | Some user_role ->
              Dream.set_field request auth_context_field
                { user_id; user_role; auth_method = Session }
          | None -> ());
          handler request)

let session_required handler request =
  match Dream.field request auth_context_field with
  | Some { auth_method = Pat _; _ } ->
      Api_utils.respond_with_error
        (`Forbidden
           "This endpoint requires an interactive session and cannot be called \
            with an API token")
  | Some { auth_method = Session; _ } -> handler request
  | None -> (
      match Dream.session_field request "user_id" with
      | Some _ -> handler request
      | None ->
          Api_utils.respond_with_error
            (`Unauthorized "You must be logged in to access this resource"))

let role_required allowed_roles handler request =
  match Dream.field request auth_context_field with
  | Some ctx ->
      if List.mem ctx.user_role allowed_roles then handler request
      else
        Api_utils.respond_with_error
          (`Forbidden "You do not have permission to access this resource")
  | None -> (
      match Dream.session_field request "user_role" with
      | None ->
          Api_utils.respond_with_error
            (`Unauthorized "You must be logged in to access this resource")
      | Some role_str -> (
          match Core.User.role_of_string role_str with
          | Ok user_role ->
              if List.mem user_role allowed_roles then handler request
              else
                Api_utils.respond_with_error
                  (`Forbidden
                     "You do not have permission to access this resource")
          | Error _ ->
              Api_utils.respond_with_error
                (`Unauthorized "Invalid user role in session")))

let check_project_access ~user_id ~user_role ~project_id =
  match user_role with
  | Core.Types.Admin | Core.Types.Lab_manager -> Lwt.return (Ok ())
  | Core.Types.Project_manager | Core.Types.Project_user ->
      let* has_access =
        Storage.Project_user.is_user_in_project ~user_id ~project_id
      in
      if has_access then Lwt.return (Ok ())
      else
        Lwt.return (Error (`Forbidden "You do not have access to this project"))

let fetch_scoped_list ~user_id ~user_role ~get_all_function
    ~get_all_user_function =
  match user_role with
  | Core.Types.Admin | Core.Types.Lab_manager -> get_all_function ()
  | Core.Types.Project_manager | Core.Types.Project_user ->
      get_all_user_function user_id

let get_session_user request =
  match Dream.field request auth_context_field with
  | Some ctx -> Lwt.return (Ok (ctx.user_id, ctx.user_role))
  | None -> (
      let user_role_str = Dream.session_field request "user_role" in
      let user_id_str = Dream.session_field request "user_id" in
      match (user_role_str, user_id_str) with
      | Some role_str, Some id_str -> (
          match
            (Core.User.role_of_string role_str, int_of_string_opt id_str)
          with
          | Ok role, Some user_id -> Lwt.return (Ok (user_id, role))
          | Error _, _ ->
              Lwt.return (Error (`Unauthorized "Invalid role in session"))
          | _, None ->
              Lwt.return (Error (`Unauthorized "Invalid user ID in session")))
      | _ -> Lwt.return (Error (`Unauthorized "Not logged in")))

let with_project_access request identifier_key f =
  let* user_id, user_role = get_session_user request in
  let identifier = Dream.param request identifier_key in
  let* project = Api_utils.find_project_by_identifier identifier in
  let* () = check_project_access ~user_id ~user_role ~project_id:project.id in
  f ~user_id ~user_role ~project

let with_plate_access request identifier_key f =
  let* user_id, user_role = get_session_user request in
  let identifier = Dream.param request identifier_key in
  let* plate = Api_utils.find_plate_by_identifier identifier in
  let* () =
    check_project_access ~user_id ~user_role ~project_id:plate.project_id
  in
  f ~user_id ~user_role ~plate

let with_sample_access request identifier_key f =
  let* user_id, user_role = get_session_user request in
  let identifier = Dream.param request identifier_key in
  let* sample = Api_utils.find_sample_by_identifier identifier in
  let* () =
    check_project_access ~user_id ~user_role ~project_id:sample.project_id
  in
  f ~user_id ~user_role ~sample
