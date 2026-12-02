(** REST API routes for Strain & Phenotyping Analytics. *)

module Storage = Exlab_storage
module Core = Exlab_core
open Lwt_result.Syntax

let parse_category_param request =
  match Api_utils.get_query_option request "category" with
  | None -> Lwt_result.return None
  | Some raw -> (
      match String.lowercase_ascii raw with
      | "all" -> Lwt_result.return None
      | _ -> (
          match Core.Types.sample_category_of_string raw with
          | Ok cat -> Lwt_result.return (Some cat)
          | Error msg -> Lwt_result.fail (`Bad_Request msg)))

let parse_metadata_filter request =
  match
    ( Api_utils.get_query_option request "metadata_key",
      Api_utils.get_query_option request "metadata_value" )
  with
  | None, None -> Lwt_result.return None
  | Some _, None ->
      Lwt_result.fail
        (`Bad_Request "'metadata_value' is required when 'metadata_key' is set.")
  | None, Some _ ->
      Lwt_result.fail
        (`Bad_Request "'metadata_key' is required when 'metadata_value' is set.")
  | Some key, Some raw_vals -> (
      match Core.String_utils.split_trimmed ~sep:',' raw_vals with
      | [] ->
          Lwt_result.fail
            (`Bad_Request "'metadata_value' must contain at least one value.")
      | vals -> Lwt_result.return (Some (key, vals)))

let scoped_user_id ~user_id ~user_role =
  match user_role with
  | Core.Types.Admin | Core.Types.Lab_manager -> None
  | Core.Types.Project_manager | Core.Types.Project_user -> Some user_id

let strains_summary_handler request =
  let result =
    let* user_id, user_role = Auth.get_session_user request in
    let* category = parse_category_param request in
    let include_archived =
      Api_utils.get_bool_query request "include_archived"
    in
    let* project_ids =
      match Api_utils.get_query_option request "project_id" with
      | None -> Lwt_result.return None
      | Some raw ->
          let parts = Core.String_utils.split_trimmed ~sep:',' raw in
          let* ids =
            List.fold_left
              (fun acc ident ->
                let* ids = acc in
                let* proj = Api_utils.find_project_by_identifier ident in
                let* () =
                  Auth.check_project_access ~user_id ~user_role
                    ~project_id:proj.id
                in
                Lwt_result.return (proj.id :: ids))
              (Lwt_result.return []) parts
          in
          Lwt_result.return (Some (List.rev ids))
    in
    let media_tool = Api_utils.get_query_option request "media_tool" in
    let* metadata_filter = parse_metadata_filter request in
    let user_id_scope = scoped_user_id ~user_id ~user_role in
    Storage.Analytics.get_strains_summary ?user_id:user_id_scope ?project_ids
      ?category ~include_archived ?media_tool ?metadata_filter ()
  in
  Api_utils.handle_response_with_export ~request
    ~filename:"exlab_strains_analytics.csv"
    ~csv_serializer:Core.Analytics.summary_to_csv
    ~json_serializer:Core.Analytics.yojson_of_strains_summary result

let routes =
  [ Dream.get "/api/v1/analytics/strains-summary" strains_summary_handler ]
