(** Plate type logic and database operations. *)

open Exlab_core.Types
open Lwt_result.Syntax
open Caqti_request.Infix
open Caqti_type.Std

(* Helpers *)

let select_fields =
  "id, uid, short_id, name, project_id, product_id, plate_format, \
   container_type, status, created_at, updated_at"

let plate_t =
  let encode (p : Exlab_core.Types.plate) =
    Ok
      ( (p.id, p.uid, p.short_id, p.name, p.project_id, p.product_id),
        ( string_of_plate_format p.plate_format,
          string_of_container_type p.container_type,
          string_of_entity_status p.status,
          p.created_at,
          p.updated_at ) )
  in
  let decode
      ( (id, uid, short_id, name, project_id, product_id),
        ( plate_format_str,
          container_type_str,
          status_str,
          created_at,
          updated_at ) ) =
    match
      ( plate_format_of_string plate_format_str,
        container_type_of_string container_type_str,
        entity_status_of_string status_str )
    with
    | Ok plate_format, Ok container_type, Ok status ->
        Ok
          ({
             plate_format;
             container_type;
             status;
             storage = None;
             id;
             uid;
             short_id;
             name;
             project_id;
             product_id;
             created_at;
             updated_at;
           }
            : Exlab_core.Types.plate)
    | Error _, _, _ ->
        Error (Printf.sprintf "Invalid plate format in DB: %s" plate_format_str)
    | _, Error _, _ ->
        Error
          (Printf.sprintf "Invalid container_type in DB: %s" container_type_str)
    | _, _, Error _ ->
        Error (Printf.sprintf "Invalid plate status in DB: %s" status_str)
  in
  let rep =
    t2
      (t6 int string string string int (option int))
      (t5 string string string float float)
  in
  Caqti_type.custom ~encode ~decode rep

(* SQL Queries *)

(* GET all plates *)
let get_all_query =
  (unit ->* plate_t) (Printf.sprintf "SELECT %s FROM plates" select_fields)

let get_all_for_user_query =
  (int ->* plate_t)
    "SELECT p.id, p.uid, p.short_id, p.name, p.project_id, p.product_id, \
     p.plate_format, p.container_type, p.status, p.created_at, p.updated_at \
     FROM plates p INNER JOIN project_users pu ON p.project_id = pu.project_id \
     WHERE pu.user_id = ?"

(* POST a new plate *)
let add_query =
  (t8 string string int (option int) string string string float ->! plate_t)
    (Printf.sprintf
       "INSERT INTO plates (uid, short_id, project_id, product_id, name, \
        plate_format, container_type, created_at)\n\
       \        VALUES (?, ?, ?, ?, ?, ?, ?, ?)\n\
       \        RETURNING %s"
       select_fields)

(* GET a plate by it's ID *)
let get_by_id_query =
  (int ->? plate_t)
    (Printf.sprintf "SELECT %s FROM plates WHERE id = ?" select_fields)

let get_by_uid_query =
  (string ->? plate_t)
    (Printf.sprintf "SELECT %s FROM plates WHERE uid = ?" select_fields)

let get_by_short_id_query =
  (string ->? plate_t)
    (Printf.sprintf "SELECT %s FROM plates WHERE short_id = ?" select_fields)

(* GET data for CSV output *)
let get_csv_data_query =
  (int ->* t3 string (option string) (option string))
    "SELECT w.coordinate, s.short_id, s.name\n\
    \     FROM wells w\n\
    \     LEFT JOIN samples s ON w.sample_id = s.id\n\
    \     WHERE w.plate_id = ?\n\
    \     ORDER BY w.id ASC"

let get_by_name_and_project_query =
  (t2 string int ->? plate_t)
    (Printf.sprintf
       "SELECT %s FROM plates WHERE name = ? AND project_id = ? AND status <> \
        'Archived'"
       select_fields)

let get_by_project_id_query =
  (int ->* plate_t)
    (Printf.sprintf "SELECT %s FROM plates WHERE project_id = ?" select_fields)

let archive_query =
  (int ->. unit) "UPDATE plates SET status = 'Archived' WHERE id = ?"

let update_query =
  (t5 string string (option int) string int ->! plate_t)
    (Printf.sprintf
       "UPDATE plates SET name = ?, status = ?, product_id = ?, container_type \
        = ? WHERE id = ? RETURNING %s"
       select_fields)

let delete_storage_location_query =
  (int ->. unit) "DELETE FROM storage_locations WHERE plate_id = ?"

let get_storage_locations_for_plates_query =
  (string ->* t3 int int (option string))
    "SELECT plate_id, storage_unit_id, slot FROM storage_locations WHERE \
     plate_id = ANY(?::int[])"

let attach_storage_summaries (module Conn : Caqti_lwt.CONNECTION)
    (plates : plate list) =
  match plates with
  | [] -> Lwt_result.return []
  | _ ->
      let plate_ids = List.map (fun (p : plate) -> p.id) plates in
      let ids_param = Utils.pg_array_string_of_ints plate_ids in
      let* loc_rows =
        Conn.collect_list get_storage_locations_for_plates_query ids_param
      in
      if loc_rows = [] then Lwt_result.return plates
      else
        let* paths_map = Storage_unit.get_all_paths_map_tx (module Conn) in
        let summary_by_plate = Hashtbl.create (List.length loc_rows) in
        List.iter
          (fun (plate_id, unit_id, slot) ->
            match Hashtbl.find_opt paths_map unit_id with
            | Some ((u : storage_unit), path_nodes, path_str) ->
                let summary : plate_storage_summary =
                  {
                    storage_unit_id = u.id;
                    storage_unit_short_id = u.short_id;
                    storage_unit_name = u.name;
                    path = path_str;
                    short_path =
                      Exlab_core.Storage_location.format_short_path path_nodes;
                    slot;
                  }
                in
                Hashtbl.replace summary_by_plate plate_id summary
            | None -> ())
          loc_rows;
        Lwt_result.return
          (List.map
             (fun (p : plate) ->
               { p with storage = Hashtbl.find_opt summary_by_plate p.id })
             plates)

let attach_storage_summary_opt (module Conn : Caqti_lwt.CONNECTION) plate_opt =
  match plate_opt with
  | None -> Lwt_result.return None
  | Some p -> (
      let* enriched = attach_storage_summaries (module Conn) [ p ] in
      match enriched with
      | [ p' ] -> Lwt_result.return (Some p')
      | _ -> Lwt_result.return (Some p))

let delete_by_id_query = (int ->. unit) "DELETE FROM plates WHERE id = ?"

let max_remaining_plate_seq_query =
  (t2 int string ->! int)
    "SELECT COALESCE(MAX(CAST(substring(short_id from '-([0-9]+)$') AS INT)), \
     0) FROM plates WHERE project_id = ? AND short_id ~ ?"

(* OCaml functions *)

(** [create conn ?seq ?category ~name ~project_id ~product_id ~plate_format]
    creates a plate within a transaction. *)
let create (module Conn : Caqti_lwt.CONNECTION) ?seq ?category
    ?(container_type = Plate_container) ~name ~project_id ~product_id
    ~(plate_format : plate_format) () =
  let open Exlab_core.Plate in
  let uid = Utils.make_uuid () in
  let created_at = Unix.time () in
  let plate_format_str = string_of_plate_format plate_format in
  let container_type_str = string_of_container_type container_type in

  let* seq =
    match seq with
    | Some s -> Lwt.return (Ok s)
    | None ->
        let scope = Short_id_counter.plate_scope_of_category category in
        Short_id_counter.reserve
          (module Conn)
          ~scope ~scope_id:project_id ~count:1
  in
  let short_id =
    Exlab_core.Plate.generate_short_id ~category ~project_id ~seq
  in

  (* Generate the plate row in the plate table *)
  let* plate =
    Conn.find add_query
      ( uid,
        short_id,
        project_id,
        product_id,
        name,
        plate_format_str,
        container_type_str,
        created_at )
  in
  let id = plate.id in

  let coordinates = generate_well_coordinates plate_format in

  if coordinates = [] then
    Lwt.return (Error (`Msg ("Invalid plate_format: " ^ plate_format_str)))
  else
    let* () =
      Lwt_list.fold_left_s
        (fun acc coord ->
          match acc with
          | Error e -> Lwt.return (Error e)
          | Ok () ->
              let* _ =
                Well.create (module Conn) ~plate_id:id ~coordinate:coord
              in
              Lwt.return (Ok ()))
        (Ok ()) coordinates
    in
    Lwt.return (Ok plate)

type create_plate_with_layout = {
  name : string;
  layouts : (string * string) list; (* well, sample_short_id *)
}

module CoordSet = Set.Make (String)

(** [create_many_with_layouts ?category ~project_id ~plate_format plates]
    creates multiple plates and layouts transactionally. *)
let create_many_with_layouts ?category ?(container_type = Plate_container)
    ~project_id ~plate_format (plates : create_plate_with_layout list) =
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let open Lwt_result.Syntax in
      (* 1. Fetch all required samples upfront *)
      let all_sample_short_ids =
        List.concat_map (fun p -> List.map snd p.layouts) plates
        |> List.sort_uniq Exlab_core.String_utils.natural_compare
      in

      let* samples =
        Sample.get_many_by_short_ids_tx (module Conn) all_sample_short_ids
      in

      let* () =
        if List.length samples <> List.length all_sample_short_ids then
          Lwt.return
            (Error (`Bad_Request "One or more sample short IDs are invalid"))
        else Lwt.return (Ok ())
      in

      let sample_map =
        List.map
          (fun (s : Exlab_core.Types.sample) -> (s.short_id, s.id))
          samples
        |> List.to_seq |> Hashtbl.of_seq
      in

      let sample_category_map =
        List.map
          (fun (s : Exlab_core.Types.sample) -> (s.short_id, s.category))
          samples
        |> List.to_seq |> Hashtbl.of_seq
      in

      (* Validate sample category compliance per plate before creation *)
      let* () =
        Lwt_list.fold_left_s
          (fun acc p_data ->
            match acc with
            | Error e -> Lwt.return (Error e)
            | Ok () -> (
                let incoming_categories =
                  List.map
                    (fun (_, sample_short_id) ->
                      Hashtbl.find sample_category_map sample_short_id)
                    p_data.layouts
                in
                match incoming_categories with
                | [] -> Lwt.return (Ok ())
                | first_cat :: rest ->
                    if List.exists (fun c -> c <> first_cat) rest then
                      Lwt.return
                        (Error
                           (`Bad_Request
                              (Printf.sprintf
                                 "Compliance Violation: Source and \
                                  Experimental samples cannot be mixed on \
                                  plate '%s'."
                                 p_data.name)))
                    else Lwt.return (Ok ())))
          (Ok ()) plates
      in

      (* 2. Reserve short IDs upfront for the entire batch *)
      let* indexed_plates =
        match plates with
        | [] -> Lwt.return (Ok [])
        | _ ->
            let scope = Short_id_counter.plate_scope_of_category category in
            let* first_seq =
              Short_id_counter.reserve
                (module Conn)
                ~scope ~scope_id:project_id ~count:(List.length plates)
            in
            Lwt.return
              (Ok
                 (List.mapi
                    (fun idx p_data -> (first_seq + idx, p_data))
                    plates))
      in

      (* 3. Create plates and their layouts *)
      let* created_plates =
        Lwt_list.fold_left_s
          (fun acc (seq, p_data) ->
            match acc with
            | Error e -> Lwt.return (Error e)
            | Ok acc_plates ->
                let* new_plate =
                  create
                    (module Conn)
                    ~seq ?category ~container_type ~name:p_data.name ~project_id
                    ~product_id:None ~plate_format ()
                in

                let* resolved_layout =
                  Lwt_list.fold_left_s
                    (fun acc_res (well, sample_short_id) ->
                      match acc_res with
                      | Error e -> Lwt.return (Error e)
                      | Ok (seen, acc) -> (
                          match
                            Exlab_core.Plate.normalize_coordinate plate_format
                              well
                          with
                          | Ok coord ->
                              if CoordSet.mem coord seen then
                                Lwt.return
                                  (Error
                                     (`Bad_Request
                                        (Printf.sprintf
                                           "Duplicate well coordinate '%s' \
                                            specified for plate '%s'"
                                           coord p_data.name)))
                              else
                                Lwt.return
                                  (Ok
                                     ( CoordSet.add coord seen,
                                       ( coord,
                                         Hashtbl.find sample_map sample_short_id
                                       )
                                       :: acc ))
                          | Error msg -> Lwt.return (Error (`Bad_Request msg))))
                    (Ok (CoordSet.empty, []))
                    p_data.layouts
                  |> Lwt.map (function
                    | Ok (_, items) -> Ok (List.rev items)
                    | Error e -> Error e)
                in

                let* () =
                  Well.update_layout_tx
                    (module Conn)
                    ~plate_id:new_plate.id resolved_layout
                in

                Lwt.return (Ok (new_plate :: acc_plates)))
          (Ok []) indexed_plates
      in
      Lwt.return (Ok (List.rev created_plates)))

(** [find conn plate_id] retrieves a plate by its ID within a transaction. *)
let find (module Conn : Caqti_lwt.CONNECTION) plate_id =
  let* result = Conn.find_opt get_by_id_query plate_id in
  Lwt.return (Ok result)

(** [add ?category ~name ~project_id ~product_id ~plate_format] creates a new
    plate. *)
let add ?category ?(container_type = Plate_container) ~name ~project_id
    ~product_id ~(plate_format : plate_format) () =
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      create
        (module Conn)
        ?category ~container_type ~name ~project_id ~product_id ~plate_format ())

(** [get_by_id id] retrieves a plate by its internal ID. *)
let get_by_id id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* row = Conn.find_opt get_by_id_query id in
      attach_storage_summary_opt (module Conn) row)

(** [get_by_uid uid] retrieves a plate by its UID. *)
let get_by_uid uid =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* row = Conn.find_opt get_by_uid_query uid in
      attach_storage_summary_opt (module Conn) row)

(** [get_by_short_id short_id] retrieves a plate by its short ID. *)
let get_by_short_id short_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* row = Conn.find_opt get_by_short_id_query short_id in
      attach_storage_summary_opt (module Conn) row)

(** [get_all ()] retrieves all plates. *)
let get_all () =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows = Conn.collect_list get_all_query () in
      attach_storage_summaries (module Conn) rows)

(** [get_all_for_user user_id] retrieves all plates accessible to a user. *)
let get_all_for_user user_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows = Conn.collect_list get_all_for_user_query user_id in
      attach_storage_summaries (module Conn) rows)

(** [get_by_project_id project_id] retrieves all plates for a given project. *)
let get_by_project_id project_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows = Conn.collect_list get_by_project_id_query project_id in
      attach_storage_summaries (module Conn) rows)

(** [get_by_name_and_project ~name ~project_id] retrieves a plate by name within
    a project. *)
let get_by_name_and_project ~name ~project_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* row =
        Conn.find_opt get_by_name_and_project_query (name, project_id)
      in
      attach_storage_summary_opt (module Conn) row)

(** [archive id] releases any physical storage slot and sets a plate's status to
    'Archived'. *)
let archive id =
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* () = Conn.exec delete_storage_location_query id in
      Conn.exec archive_query id)

(** [update ~id ~name ~status ~product_id ?container_type ()] updates a plate's
    mutable fields, releasing any physical storage slot when archiving. *)
let update ~id ~name ~status ~product_id ?container_type () =
  let status_str = string_of_entity_status status in
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* existing_opt = Conn.find_opt get_by_id_query id in
      let next_ct =
        match (container_type, existing_opt) with
        | Some ct, _ -> ct
        | None, Some existing -> existing.container_type
        | None, None -> Plate_container
      in
      let* () =
        if status = Archived then Conn.exec delete_storage_location_query id
        else Lwt_result.return ()
      in
      let* updated =
        Conn.find update_query
          (name, status_str, product_id, string_of_container_type next_ct, id)
      in
      let* enriched = attach_storage_summaries (module Conn) [ updated ] in
      match enriched with
      | [ p ] -> Lwt_result.return p
      | _ -> Lwt_result.return updated)

(** [delete_permanent id] permanently deletes a plate (cascading its wells and
    plate-level result values) and rewinds the project's trailing plate sequence
    counter to the highest remaining plate sequence number (or 0 if none
    remain). *)
let delete_permanent id =
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* plate_opt = Conn.find_opt get_by_id_query id in
      match plate_opt with
      | None -> Lwt_result.return false
      | Some plate ->
          let scope, prefix_char =
            if String.starts_with ~prefix:"S-" plate.short_id then
              (Short_id_counter.Source_plate, "S")
            else (Short_id_counter.Experimental_plate, "P")
          in
          let pattern =
            Printf.sprintf "^%s-%d-[0-9]+$" prefix_char plate.project_id
          in
          let* () =
            Short_id_counter.lock
              (module Conn)
              ~scope ~scope_id:plate.project_id
          in
          let* () = Conn.exec delete_by_id_query plate.id in
          let* max_seq =
            Conn.find max_remaining_plate_seq_query (plate.project_id, pattern)
          in
          let* () =
            Short_id_counter.sync_max_value
              (module Conn)
              ~scope ~scope_id:plate.project_id ~max_value:max_seq
          in
          Lwt_result.return true)
