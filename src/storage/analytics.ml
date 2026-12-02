(** PostgreSQL read-only aggregation queries for Strain & Phenotyping Analytics.
*)

open Exlab_core.Types
open Lwt_result.Syntax
open Caqti_request.Infix
open Caqti_type.Std

let project_row_t =
  let encode _ = Error "project_row_t is read-only" in
  let decode (id, short_id, name, status_str, metadata_str) =
    match entity_status_of_string status_str with
    | Ok status -> (
        try
          let metadata = Option.map Yojson.Safe.from_string metadata_str in
          Ok Exlab_core.Analytics.{ id; short_id; name; status; metadata }
        with _ -> Error "Failed to parse project metadata JSON")
    | Error e -> Error e
  in
  Caqti_type.custom ~encode ~decode
    (t5 int string string string (option string))

let sample_strain_row_t =
  let encode _ = Error "sample_strain_row_t is read-only" in
  let decode
      ( (project_id, sample_id, category_str, status_str, strain_id),
        (community_id, genus, species, domain, taxonomic_group) ) =
    match
      ( sample_category_of_string category_str,
        entity_status_of_string status_str )
    with
    | Ok category, Ok sample_status ->
        Ok
          Exlab_core.Analytics.
            {
              project_id;
              sample_id;
              category;
              sample_status;
              strain_id;
              community_id;
              genus;
              species;
              domain;
              taxonomic_group;
            }
    | Error e, _ | _, Error e -> Error e
  in
  Caqti_type.custom ~encode ~decode
    (t2
       (t5 int int string string (option int))
       (t5 (option int) (option string) (option string) (option string)
          (option string)))

let plate_row_t =
  let encode _ = Error "plate_row_t is read-only" in
  let decode (plate_id, plate_short_id, project_id, occupied_wells) =
    Ok
      Exlab_core.Analytics.
        { plate_id; plate_short_id; project_id; occupied_wells }
  in
  Caqti_type.custom ~encode ~decode (t4 int string int int)

let plate_strain_well_row_t =
  let encode _ = Error "plate_strain_well_row_t is read-only" in
  let decode (plate_short_id, project_id, strain_id, well_count) =
    Ok
      Exlab_core.Analytics.{ plate_short_id; project_id; strain_id; well_count }
  in
  Caqti_type.custom ~encode ~decode (t4 string int int int)

let canonical_run_row_t =
  let encode _ = Error "canonical_run_row_t is read-only" in
  let decode
      ( project_id,
        tool_name,
        version_number,
        storage_base_uri,
        summary_metrics_str,
        plate_media_str ) =
    try
      let summary_metrics =
        Option.map Yojson.Safe.from_string summary_metrics_str
      in
      let plate_media = Option.map Yojson.Safe.from_string plate_media_str in
      Ok
        Exlab_core.Analytics.
          {
            project_id;
            tool_name;
            version_number;
            storage_base_uri;
            summary_metrics;
            plate_media;
          }
    with _ -> Error "Failed to parse JSON columns in analysis_runs"
  in
  Caqti_type.custom ~encode ~decode
    (t6 int string int string (option string) (option string))

let list_all_projects_query =
  (unit ->* project_row_t)
    "SELECT id, short_id, name, status, metadata::text FROM projects ORDER BY \
     id ASC"

let list_user_projects_query =
  (int ->* project_row_t)
    "SELECT p.id, p.short_id, p.name, p.status, p.metadata::text FROM projects \
     p INNER JOIN project_users pu ON pu.project_id = p.id WHERE pu.user_id = \
     ? ORDER BY p.id ASC"

let sample_strain_rows_query =
  (string ->* sample_strain_row_t)
    "SELECT s.project_id, s.id, s.category, s.status, s.strain_id, \
     s.community_id, st.genus, st.species, st.domain, st.taxonomic_group FROM \
     samples s LEFT JOIN strains st ON st.id = s.strain_id WHERE s.project_id \
     = ANY(?::int[])"

let plates_query =
  (t2 string bool ->* plate_row_t)
    "SELECT p.id, p.short_id, p.project_id, (SELECT COUNT(*)::int FROM wells w \
     WHERE w.plate_id = p.id AND w.sample_id IS NOT NULL) AS occupied_wells \
     FROM plates p WHERE p.project_id = ANY(?::int[]) AND p.container_type = \
     'Plate' AND (? OR p.status <> 'Archived')"

let canonical_runs_query =
  (string ->* canonical_run_row_t)
    "SELECT project_id, tool_name, version_number, storage_base_uri, \
     summary_metrics::text, plate_media::text FROM analysis_runs WHERE \
     is_canonical = TRUE AND project_id = ANY(?::int[]) ORDER BY project_id \
     ASC, tool_name ASC"

let plate_strain_wells_query =
  (t2 string bool ->* plate_strain_well_row_t)
    "SELECT p.short_id, p.project_id, s.strain_id, COUNT(w.id)::int FROM wells \
     w INNER JOIN plates p ON p.id = w.plate_id INNER JOIN samples s ON s.id = \
     w.sample_id WHERE p.project_id = ANY(?::int[]) AND s.strain_id IS NOT \
     NULL AND (? OR (p.status <> 'Archived' AND s.status <> 'Archived')) GROUP \
     BY p.short_id, p.project_id, s.strain_id"

let count_catalog_strains_query =
  (unit ->! int) "SELECT COUNT(*)::int FROM strains"

let get_strains_summary ?user_id ?project_ids ?category
    ?(include_archived = false) ?media_tool ?metadata_filter () =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* all_projects =
        match user_id with
        | None -> Conn.collect_list list_all_projects_query ()
        | Some uid -> Conn.collect_list list_user_projects_query uid
      in
      let filtered_projects =
        all_projects
        |> List.filter (fun (p : Exlab_core.Analytics.project_row) ->
            let status_ok = include_archived || p.status <> Archived in
            let id_ok =
              match project_ids with
              | None -> true
              | Some ids -> List.mem p.id ids
            in
            let meta_ok =
              match metadata_filter with
              | None -> true
              | Some (key, values) ->
                  Exlab_core.Analytics.project_matches_metadata_filter ~key
                    ~values p
            in
            status_ok && id_ok && meta_ok)
      in
      let selected_ids =
        List.map
          (fun (p : Exlab_core.Analytics.project_row) -> p.id)
          filtered_projects
      in
      let* sample_rows, plates, canonical_runs, plate_strain_wells =
        if selected_ids = [] then Lwt_result.return ([], [], [], [])
        else
          let id_arr = Utils.pg_array_string_of_ints selected_ids in
          let* s_rows = Conn.collect_list sample_strain_rows_query id_arr in
          let* p_rows =
            Conn.collect_list plates_query (id_arr, include_archived)
          in
          let* r_rows = Conn.collect_list canonical_runs_query id_arr in
          let* psw_rows =
            if r_rows = [] then Lwt_result.return []
            else
              Conn.collect_list plate_strain_wells_query
                (id_arr, include_archived)
          in
          Lwt_result.return (s_rows, p_rows, r_rows, psw_rows)
      in
      let* total_catalog_strains = Conn.find count_catalog_strains_query () in
      Lwt_result.return
        (Exlab_core.Analytics.compute_summary ~projects:filtered_projects
           ~sample_rows ~plates ~plate_strain_wells ~canonical_runs
           ~total_catalog_strains ?category ~include_archived ?media_tool ()))
