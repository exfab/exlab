(** REST API routes for hierarchical physical storage units, container
    placements, 1-step cryovial storage, and freezer inventory search. *)

module Storage = Exlab_storage
module Core = Exlab_core
module Api = Api_types.PhysicalStorage
open Lwt_result.Syntax

let is_manager_or_admin = function
  | Core.Types.Admin | Core.Types.Lab_manager -> true
  | Core.Types.Project_manager | Core.Types.Project_user -> false

let require_manager_or_admin ~user_role ~action =
  if is_manager_or_admin user_role then Lwt_result.return ()
  else
    Lwt_result.fail
      (`Forbidden
         (Printf.sprintf "Only Admin or Lab Manager users can %s." action))

let resolve_optional_unit_id ~storage_unit_id ~storage_unit_identifier =
  match
    (storage_unit_id, Core.String_utils.clean_option storage_unit_identifier)
  with
  | Some id, _ -> Lwt_result.return (Some id)
  | None, Some ident ->
      let* unit = Api_utils.find_storage_unit_by_identifier ident in
      Lwt_result.return (Some unit.id)
  | None, None -> Lwt_result.return None

let resolve_required_unit_id ~storage_unit_id ~storage_unit_identifier =
  let* unit_id_opt =
    resolve_optional_unit_id ~storage_unit_id ~storage_unit_identifier
  in
  match unit_id_opt with
  | Some id -> Lwt_result.return id
  | None ->
      Lwt_result.fail
        (`Bad_Request
           "Either 'storage_unit_id' or 'storage_unit_identifier' is required.")

let to_placement_response (location, unit, path, path_string) :
    Api.placement_response =
  { location; unit; path; path_string }

let get_accessible_project_set ~user_id ~user_role =
  if is_manager_or_admin user_role then Lwt_result.return None
  else
    let* projects = Storage.Project.get_all_for_user user_id in
    let tbl = Hashtbl.create (List.length projects) in
    List.iter
      (fun (p : Core.Types.project) -> Hashtbl.replace tbl p.id true)
      projects;
    Lwt_result.return (Some tbl)

let list_storage_units_handler request =
  let result =
    let* _user_id, _user_role = Auth.get_session_user request in
    let* unit_type_filter =
      match Api_utils.get_query_option request "unit_type" with
      | None -> Lwt_result.return None
      | Some raw -> (
          match Core.Types.storage_unit_type_of_string raw with
          | Ok t -> Lwt_result.return (Some t)
          | Error msg -> Lwt_result.fail (`Bad_Request msg))
    in
    let parent_id_filter =
      Api_utils.get_query_option request "parent_id"
      |> Option.map (fun s ->
          if String.lowercase_ascii s = "root" then `Root
          else
            match int_of_string_opt s with
            | Some pid -> `Parent pid
            | None -> `Invalid)
    in
    let* () =
      match parent_id_filter with
      | Some `Invalid ->
          Lwt_result.fail (`Bad_Request "Invalid parent_id query parameter.")
      | _ -> Lwt_result.return ()
    in
    let* enriched = Storage.Storage_unit.get_all_with_counts () in
    let filtered =
      List.filter
        (fun ((u : Core.Types.storage_unit), _, _, _, _) ->
          let type_ok =
            match unit_type_filter with
            | None -> true
            | Some t -> u.unit_type = t
          in
          let parent_ok =
            match parent_id_filter with
            | None -> true
            | Some `Root -> Option.is_none u.parent_id
            | Some (`Parent pid) -> u.parent_id = Some pid
            | Some `Invalid -> false
          in
          type_ok && parent_ok)
        enriched
    in
    let data =
      List.map
        (fun (unit, path, path_string, child_count, plate_count) ->
          Api.{ unit; path; path_string; child_count; plate_count })
        filtered
    in
    Lwt_result.return
      ({ data; count = List.length data } : Api.unit_list_response)
  in
  Api_utils.handle_response ~serializer:Api.yojson_of_unit_list_response result

let create_storage_unit_handler request =
  let result =
    let* _user_id, user_role = Auth.get_session_user request in
    let* req = Api_utils.parse_body_json Api.unit_create_of_yojson request in
    let* () =
      if req.unit_type = Core.Types.Lab then
        require_manager_or_admin ~user_role
          ~action:"create top-level Lab storage units"
      else Lwt_result.return ()
    in
    Storage.Storage_unit.create ~name:req.name ~unit_type:req.unit_type
      ?parent_id:req.parent_id ?parent_slot:req.parent_slot
      ~layout_kind:req.layout_kind ?layout_rows:req.layout_rows
      ?layout_cols:req.layout_cols ?notes:req.notes ?metadata:req.metadata ()
  in
  Api_utils.handle_response ~status:`Created
    ~serializer:Core.Types.yojson_of_storage_unit result

let get_storage_unit_handler request =
  let result =
    let* user_id, user_role = Auth.get_session_user request in
    let identifier = Dream.param request "identifier" in
    let* unit = Api_utils.find_storage_unit_by_identifier identifier in
    let* path = Storage.Storage_unit.get_path unit.id in
    let path_string = Core.Storage_location.format_path path in
    let* children = Storage.Storage_unit.get_children (Some unit.id) in
    let* placed = Storage.Storage_location.get_by_unit_id unit.id in
    let* accessible_projects_opt =
      get_accessible_project_set ~user_id ~user_role
    in
    let can_see_project project_id =
      match accessible_projects_opt with
      | None -> true
      | Some tbl -> Hashtbl.mem tbl project_id
    in
    let placements =
      List.map
        (fun (entry : Storage.Storage_location.placed_plate) ->
          if can_see_project entry.plate.project_id then
            Api.
              {
                slot = entry.location.slot;
                occupied = true;
                redacted = false;
                location_id = Some entry.location.id;
                plate_id = Some entry.plate.id;
                plate_short_id = Some entry.plate.short_id;
                plate_name = Some entry.plate.name;
                project_id = Some entry.plate.project_id;
                container_type = Some entry.plate.container_type;
                plate_format = Some entry.plate.plate_format;
                sample_count = Some entry.sample_count;
                notes = entry.location.notes;
              }
          else
            Api.
              {
                slot = entry.location.slot;
                occupied = true;
                redacted = true;
                location_id = None;
                plate_id = None;
                plate_short_id = None;
                plate_name = None;
                project_id = None;
                container_type = None;
                plate_format = None;
                sample_count = None;
                notes = None;
              })
        placed
    in
    Lwt_result.return Api.{ unit; path; path_string; children; placements }
  in
  Api_utils.handle_response ~serializer:Api.yojson_of_unit_detailed result

let update_storage_unit_handler request =
  let result =
    let* _user_id, user_role = Auth.get_session_user request in
    let identifier = Dream.param request "identifier" in
    let* existing = Api_utils.find_storage_unit_by_identifier identifier in
    let* req = Api_utils.parse_body_json Api.unit_update_of_yojson request in
    let* () =
      if existing.unit_type = Core.Types.Lab || req.unit_type = Core.Types.Lab
      then
        require_manager_or_admin ~user_role
          ~action:"modify Lab-level storage units"
      else Lwt_result.return ()
    in
    Storage.Storage_unit.update ~id:existing.id ~name:req.name
      ~unit_type:req.unit_type ?parent_id:req.parent_id
      ?parent_slot:req.parent_slot ~layout_kind:req.layout_kind
      ?layout_rows:req.layout_rows ?layout_cols:req.layout_cols ?notes:req.notes
      ?metadata:req.metadata ()
  in
  Api_utils.handle_response ~serializer:Core.Types.yojson_of_storage_unit result

let delete_storage_unit_handler request =
  let result =
    let* _user_id, user_role = Auth.get_session_user request in
    let* () =
      require_manager_or_admin ~user_role ~action:"delete storage units"
    in
    let identifier = Dream.param request "identifier" in
    let* existing = Api_utils.find_storage_unit_by_identifier identifier in
    Storage.Storage_unit.delete existing.id
  in
  Api_utils.handle_unit_result result

let get_plate_storage_handler request =
  let result =
    Auth.with_plate_access request "identifier"
      (fun ~user_id:_ ~user_role:_ ~plate ->
        let* loc_opt = Storage.Storage_location.get_by_plate_id plate.id in
        let placement = Option.map to_placement_response loc_opt in
        Lwt_result.return Api.{ placement })
  in
  Api_utils.handle_response ~serializer:Api.yojson_of_plate_storage_response
    result

let put_plate_storage_handler request =
  let result =
    Auth.with_plate_access request "identifier"
      (fun ~user_id:_ ~user_role:_ ~plate ->
        let* req =
          Api_utils.parse_body_json Api.place_request_of_yojson request
        in
        let* storage_unit_id =
          resolve_required_unit_id ~storage_unit_id:req.storage_unit_id
            ~storage_unit_identifier:req.storage_unit_identifier
        in
        let* placed =
          Storage.Storage_location.upsert_for_plate ~plate_id:plate.id
            ~storage_unit_id ?slot:req.slot ?notes:req.notes
            ?metadata:req.metadata ()
        in
        Lwt_result.return (to_placement_response placed))
  in
  Api_utils.handle_response ~serializer:Api.yojson_of_placement_response result

let delete_plate_storage_handler request =
  let result =
    Auth.with_plate_access request "identifier"
      (fun ~user_id:_ ~user_role:_ ~plate ->
        Storage.Storage_location.delete_by_plate_id plate.id)
  in
  Api_utils.handle_unit_result result

let get_sample_storage_handler request =
  let result =
    Auth.with_sample_access request "identifier"
      (fun ~user_id:_ ~user_role:_ ~sample ->
        let* entries = Storage.Storage_location.get_by_sample_id sample.id in
        Lwt_result.return
          ({ data = entries; count = List.length entries }
            : Api.sample_storage_list_response))
  in
  Api_utils.handle_response
    ~serializer:Api.yojson_of_sample_storage_list_response result

let create_sample_cryovial_handler request =
  let result =
    Auth.with_sample_access request "identifier"
      (fun ~user_id:_ ~user_role:_ ~sample ->
        let* req =
          Api_utils.parse_body_json Api.create_cryovial_request_of_yojson
            request
        in
        let* storage_unit_id =
          resolve_optional_unit_id ~storage_unit_id:req.storage_unit_id
            ~storage_unit_identifier:req.storage_unit_identifier
        in
        let name =
          match Core.String_utils.clean_option req.name with
          | Some n -> n
          | None -> Printf.sprintf "%s Cryovial" sample.short_id
        in
        let* plate, storage_opt =
          Storage.Storage_location.create_cryovial_and_store ~sample ~name
            ?storage_unit_id ?slot:req.slot ?notes:req.notes ()
        in
        let storage = Option.map to_placement_response storage_opt in
        Lwt_result.return Api.{ plate; storage })
  in
  Api_utils.handle_response ~status:`Created
    ~serializer:Api.yojson_of_create_cryovial_response result

let get_strain_storage_handler request =
  let result =
    let* user_id, user_role = Auth.get_session_user request in
    let identifier = Dream.param request "identifier" in
    let* strain = Api_utils.find_strain_by_identifier identifier in
    let scoped_uid =
      if is_manager_or_admin user_role then None else Some user_id
    in
    let* entries =
      Storage.Storage_location.get_by_strain_id ?user_id:scoped_uid strain.id
    in
    Lwt_result.return
      ({ data = entries; count = List.length entries }
        : Api.sample_storage_list_response)
  in
  Api_utils.handle_response
    ~serializer:Api.yojson_of_sample_storage_list_response result

let get_project_sample_storage_handler request =
  let result =
    Auth.with_project_access request "identifier"
      (fun ~user_id:_ ~user_role:_ ~project ->
        let* entries =
          Storage.Storage_location.get_by_project_samples project.id
        in
        Lwt_result.return
          ({ data = entries; count = List.length entries }
            : Api.sample_storage_list_response))
  in
  Api_utils.handle_response
    ~serializer:Api.yojson_of_sample_storage_list_response result

let list_storage_locations_handler request =
  let result =
    let* user_id, user_role = Auth.get_session_user request in
    let* root_unit_id =
      let unit_param =
        match Api_utils.get_query_option request "unit" with
        | Some _ as v -> v
        | None -> Api_utils.get_query_option request "unit_id"
      in
      match unit_param with
      | None -> Lwt_result.return None
      | Some ident ->
          let* unit = Api_utils.find_storage_unit_by_identifier ident in
          Lwt_result.return (Some unit.id)
    in
    let* project_id =
      match Api_utils.get_query_option request "project_id" with
      | None -> Lwt_result.return None
      | Some raw -> (
          match int_of_string_opt raw with
          | Some pid -> Lwt_result.return (Some pid)
          | None ->
              let* proj = Api_utils.find_project_by_identifier raw in
              Lwt_result.return (Some proj.id))
    in
    let* container_type =
      match Api_utils.get_query_option request "container_type" with
      | None -> Lwt_result.return None
      | Some raw -> (
          match Core.Types.container_type_of_string raw with
          | Ok ct -> Lwt_result.return (Some ct)
          | Error msg -> Lwt_result.fail (`Bad_Request msg))
    in
    let search = Api_utils.get_query_option request "q" in
    let scoped_uid =
      if is_manager_or_admin user_role then None else Some user_id
    in
    let* placed =
      Storage.Storage_location.get_all_filtered ?user_id:scoped_uid
        ?root_unit_id ?project_id ?container_type ?search ()
    in
    let data =
      List.map
        (fun (entry : Storage.Storage_location.placed_plate) ->
          Api.
            {
              location = entry.location;
              plate = entry.plate;
              unit = entry.unit;
              path = entry.path;
              path_string = entry.path_string;
              sample_count = entry.sample_count;
            })
        placed
    in
    Lwt_result.return
      ({ data; count = List.length data } : Api.inventory_list_response)
  in
  Api_utils.handle_response ~serializer:Api.yojson_of_inventory_list_response
    result

let routes =
  [
    Dream.get "/api/v1/storage-units" list_storage_units_handler;
    Dream.post "/api/v1/storage-units" create_storage_unit_handler;
    Dream.get "/api/v1/storage-units/:identifier" get_storage_unit_handler;
    Dream.put "/api/v1/storage-units/:identifier" update_storage_unit_handler;
    Dream.delete "/api/v1/storage-units/:identifier" delete_storage_unit_handler;
    Dream.get "/api/v1/plates/:identifier/storage" get_plate_storage_handler;
    Dream.put "/api/v1/plates/:identifier/storage" put_plate_storage_handler;
    Dream.delete "/api/v1/plates/:identifier/storage"
      delete_plate_storage_handler;
    Dream.get "/api/v1/samples/:identifier/storage" get_sample_storage_handler;
    Dream.post "/api/v1/samples/:identifier/cryovials"
      create_sample_cryovial_handler;
    Dream.get "/api/v1/strains/:identifier/storage" get_strain_storage_handler;
    Dream.get "/api/v1/projects/:identifier/sample-storage"
      get_project_sample_storage_handler;
    Dream.get "/api/v1/storage-locations" list_storage_locations_handler;
  ]
