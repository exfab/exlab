(** PostgreSQL storage operations for physical container placements
    ([storage_locations]) and sample/strain freezer location lookups. *)

open Exlab_core.Types
open Lwt_result.Syntax
open Caqti_request.Infix
open Caqti_type.Std

type placed_plate = {
  location : storage_location;
  plate : plate;
  unit : storage_unit;
  path : storage_path_node list;
  path_string : string;
  sample_count : int;
}

let select_fields =
  "id, uid, plate_id, storage_unit_id, slot, notes, metadata::text, \
   created_at, updated_at"

let location_t =
  let encode (l : storage_location) =
    let metadata_str = Option.map Yojson.Safe.to_string l.metadata in
    Ok
      ( (l.id, l.uid, l.plate_id, l.storage_unit_id, l.slot),
        (l.notes, metadata_str, l.created_at, l.updated_at) )
  in
  let decode
      ( (id, uid, plate_id, storage_unit_id, slot),
        (notes, metadata_str, created_at, updated_at) ) =
    let metadata = Option.map Yojson.Safe.from_string metadata_str in
    Ok
      {
        id;
        uid;
        plate_id;
        storage_unit_id;
        slot;
        notes;
        metadata;
        created_at;
        updated_at;
      }
  in
  let rep =
    t2
      (t5 int string int int (option string))
      (t4 (option string) (option string) float float)
  in
  Caqti_type.custom ~encode ~decode rep

let upsert_query =
  (t7 string int int (option string) (option string) (option string) float
  ->! location_t)
    (Printf.sprintf
       "INSERT INTO storage_locations (uid, plate_id, storage_unit_id, slot, \
        notes, metadata, created_at) VALUES (?, ?, ?, ?, ?, ?::jsonb, ?) ON \
        CONFLICT (plate_id) DO UPDATE SET storage_unit_id = \
        EXCLUDED.storage_unit_id, slot = EXCLUDED.slot, notes = \
        EXCLUDED.notes, metadata = EXCLUDED.metadata RETURNING %s"
       select_fields)

let delete_by_plate_id_query =
  (int ->. unit) "DELETE FROM storage_locations WHERE plate_id = ?"

let get_by_plate_id_query =
  (int ->? location_t)
    (Printf.sprintf "SELECT %s FROM storage_locations WHERE plate_id = ?"
       select_fields)

let placed_plate_row_t = t3 location_t Plate.plate_t int

let get_by_unit_id_query =
  (int ->* placed_plate_row_t)
    "SELECT sl.id, sl.uid, sl.plate_id, sl.storage_unit_id, sl.slot, sl.notes, \
     sl.metadata::text, sl.created_at, sl.updated_at, p.id, p.uid, p.short_id, \
     p.name, p.project_id, p.product_id, p.plate_format, p.container_type, \
     p.status, p.created_at, p.updated_at, (SELECT COUNT(*) FROM wells w WHERE \
     w.plate_id = p.id AND w.sample_id IS NOT NULL) FROM storage_locations sl \
     INNER JOIN plates p ON p.id = sl.plate_id WHERE sl.storage_unit_id = ? \
     AND p.status <> 'Archived'"

let get_all_placed_query =
  (unit ->* placed_plate_row_t)
    "SELECT sl.id, sl.uid, sl.plate_id, sl.storage_unit_id, sl.slot, sl.notes, \
     sl.metadata::text, sl.created_at, sl.updated_at, p.id, p.uid, p.short_id, \
     p.name, p.project_id, p.product_id, p.plate_format, p.container_type, \
     p.status, p.created_at, p.updated_at, (SELECT COUNT(*) FROM wells w WHERE \
     w.plate_id = p.id AND w.sample_id IS NOT NULL) FROM storage_locations sl \
     INNER JOIN plates p ON p.id = sl.plate_id WHERE p.status <> 'Archived'"

let get_all_placed_for_user_query =
  (int ->* placed_plate_row_t)
    "SELECT sl.id, sl.uid, sl.plate_id, sl.storage_unit_id, sl.slot, sl.notes, \
     sl.metadata::text, sl.created_at, sl.updated_at, p.id, p.uid, p.short_id, \
     p.name, p.project_id, p.product_id, p.plate_format, p.container_type, \
     p.status, p.created_at, p.updated_at, (SELECT COUNT(*) FROM wells w WHERE \
     w.plate_id = p.id AND w.sample_id IS NOT NULL) FROM storage_locations sl \
     INNER JOIN plates p ON p.id = sl.plate_id INNER JOIN project_users pu ON \
     pu.project_id = p.project_id WHERE pu.user_id = ? AND p.status <> \
     'Archived'"

let sample_entry_row_t =
  t2 (t7 int string int string string string string) location_t

let get_by_sample_id_query =
  (int ->* sample_entry_row_t)
    "SELECT s.id, s.short_id, p.id, p.short_id, p.name, p.container_type, \
     w.coordinate, sl.id, sl.uid, sl.plate_id, sl.storage_unit_id, sl.slot, \
     sl.notes, sl.metadata::text, sl.created_at, sl.updated_at FROM samples s \
     INNER JOIN wells w ON w.sample_id = s.id INNER JOIN plates p ON \
     w.plate_id = p.id INNER JOIN storage_locations sl ON sl.plate_id = p.id \
     WHERE s.id = ? AND p.status <> 'Archived'"

let get_by_strain_id_query =
  (int ->* sample_entry_row_t)
    "SELECT s.id, s.short_id, p.id, p.short_id, p.name, p.container_type, \
     w.coordinate, sl.id, sl.uid, sl.plate_id, sl.storage_unit_id, sl.slot, \
     sl.notes, sl.metadata::text, sl.created_at, sl.updated_at FROM samples s \
     INNER JOIN wells w ON w.sample_id = s.id INNER JOIN plates p ON \
     w.plate_id = p.id INNER JOIN storage_locations sl ON sl.plate_id = p.id \
     WHERE s.strain_id = ? AND s.status <> 'Archived' AND p.status <> \
     'Archived'"

let get_by_strain_id_for_user_query =
  (t2 int int ->* sample_entry_row_t)
    "SELECT s.id, s.short_id, p.id, p.short_id, p.name, p.container_type, \
     w.coordinate, sl.id, sl.uid, sl.plate_id, sl.storage_unit_id, sl.slot, \
     sl.notes, sl.metadata::text, sl.created_at, sl.updated_at FROM samples s \
     INNER JOIN wells w ON w.sample_id = s.id INNER JOIN plates p ON \
     w.plate_id = p.id INNER JOIN storage_locations sl ON sl.plate_id = p.id \
     INNER JOIN project_users pu ON pu.project_id = p.project_id WHERE \
     s.strain_id = ? AND pu.user_id = ? AND s.status <> 'Archived' AND \
     p.status <> 'Archived'"

let get_by_project_samples_query =
  (int ->* sample_entry_row_t)
    "SELECT s.id, s.short_id, p.id, p.short_id, p.name, p.container_type, \
     w.coordinate, sl.id, sl.uid, sl.plate_id, sl.storage_unit_id, sl.slot, \
     sl.notes, sl.metadata::text, sl.created_at, sl.updated_at FROM samples s \
     INNER JOIN wells w ON w.sample_id = s.id INNER JOIN plates p ON \
     w.plate_id = p.id INNER JOIN storage_locations sl ON sl.plate_id = p.id \
     WHERE s.project_id = ? AND s.status <> 'Archived' AND p.status <> \
     'Archived'"

let plate_search_terms_query =
  (string ->* t2 int string)
    "SELECT DISTINCT w.plate_id, CONCAT_WS(' ', s.short_id, st.genus, \
     st.species, st.strain_name) FROM wells w INNER JOIN samples s ON s.id = \
     w.sample_id LEFT JOIN strains st ON st.id = s.strain_id WHERE w.plate_id \
     = ANY(?::int[])"

let compare_slot_opt a b =
  match (a, b) with
  | Some sa, Some sb -> Exlab_core.String_utils.natural_compare sa sb
  | Some _, None -> -1
  | None, Some _ -> 1
  | None, None -> 0

let sort_placed_plates items =
  List.stable_sort
    (fun (a : placed_plate) (b : placed_plate) ->
      let p_cmp =
        Exlab_core.String_utils.natural_compare a.path_string b.path_string
      in
      if p_cmp <> 0 then p_cmp
      else
        let s_cmp = compare_slot_opt a.location.slot b.location.slot in
        if s_cmp <> 0 then s_cmp
        else
          Exlab_core.String_utils.natural_compare a.plate.short_id
            b.plate.short_id)
    items

let sort_sample_entries entries =
  List.stable_sort
    (fun (a : sample_storage_entry) (b : sample_storage_entry) ->
      let p_cmp =
        Exlab_core.String_utils.natural_compare a.path_string b.path_string
      in
      if p_cmp <> 0 then p_cmp
      else
        let s_cmp = compare_slot_opt a.location.slot b.location.slot in
        if s_cmp <> 0 then s_cmp
        else
          let pl_cmp =
            Exlab_core.String_utils.natural_compare a.plate_short_id
              b.plate_short_id
          in
          if pl_cmp <> 0 then pl_cmp
          else
            Exlab_core.String_utils.natural_compare a.well_coordinate
              b.well_coordinate)
    entries

let hydrate_sample_entries (module Conn : Caqti_lwt.CONNECTION) rows =
  if rows = [] then Lwt_result.return []
  else
    let* paths_map = Storage_unit.get_all_paths_map_tx (module Conn) in
    let entries =
      List.filter_map
        (fun ( ( sample_id,
                 sample_short_id,
                 plate_id,
                 plate_short_id,
                 plate_name,
                 ct_str,
                 well_coordinate ),
               (location : storage_location) ) ->
          match
            ( container_type_of_string ct_str,
              Hashtbl.find_opt paths_map location.storage_unit_id )
          with
          | Ok container_type, Some (unit, path, path_string) ->
              Some
                {
                  sample_id;
                  sample_short_id;
                  plate_id;
                  plate_short_id;
                  plate_name;
                  container_type;
                  well_coordinate;
                  location;
                  unit;
                  path;
                  path_string;
                }
          | _ -> None)
        rows
    in
    Lwt_result.return (sort_sample_entries entries)

let hydrate_placed_plates (module Conn : Caqti_lwt.CONNECTION) rows =
  if rows = [] then Lwt_result.return []
  else
    let* paths_map = Storage_unit.get_all_paths_map_tx (module Conn) in
    let items =
      List.filter_map
        (fun ((location : storage_location), (plate : plate), sample_count) ->
          match Hashtbl.find_opt paths_map location.storage_unit_id with
          | Some (unit, path, path_string) ->
              let summary : plate_storage_summary =
                {
                  storage_unit_id = unit.id;
                  storage_unit_short_id = unit.short_id;
                  storage_unit_name = unit.name;
                  path = path_string;
                  short_path =
                    Exlab_core.Storage_location.format_short_path path;
                  slot = location.slot;
                }
              in
              Some
                {
                  location;
                  plate = { plate with storage = Some summary };
                  unit;
                  path;
                  path_string;
                  sample_count;
                }
          | None -> None)
        rows
    in
    Lwt_result.return (sort_placed_plates items)

let upsert_for_plate_tx (module Conn : Caqti_lwt.CONNECTION) ~plate_id
    ~storage_unit_id ?slot ?notes ?metadata () =
  let* unit_opt = Storage_unit.find_tx (module Conn) storage_unit_id in
  match unit_opt with
  | None ->
      Lwt_result.fail
        (`Not_Found
           (Printf.sprintf "Storage unit %d not found." storage_unit_id))
  | Some unit ->
      if not (Exlab_core.Storage_location.can_hold_containers unit.unit_type)
      then
        Lwt_result.fail
          (`Bad_Request
             (Printf.sprintf
                "Containers cannot be placed directly in a %s ('%s'). Choose a \
                 Freezer, Shelf, Rack, or Box."
                (string_of_storage_unit_type unit.unit_type)
                unit.name))
      else
        let* normalized_slot =
          match Exlab_core.Storage_location.normalize_slot ~unit slot with
          | Ok s -> Lwt_result.return s
          | Error msg -> Lwt_result.fail (`Bad_Request msg)
        in
        let* () =
          match normalized_slot with
          | None -> Lwt_result.return ()
          | Some s ->
              Storage_unit.check_slot_available_tx
                (module Conn)
                ~unit_id:unit.id ~slot:s ~exclude_plate_id:plate_id ()
        in
        let uid = Utils.make_uuid () in
        let created_at = Unix.time () in
        let clean_notes = Exlab_core.String_utils.clean_option notes in
        let metadata_str = Option.map Yojson.Safe.to_string metadata in
        let* location =
          Conn.find upsert_query
            ( uid,
              plate_id,
              unit.id,
              normalized_slot,
              clean_notes,
              metadata_str,
              created_at )
        in
        let* path = Storage_unit.get_path_tx (module Conn) unit.id in
        let path_str = Exlab_core.Storage_location.format_path path in
        Lwt_result.return (location, unit, path, path_str)

let upsert_for_plate ~plate_id ~storage_unit_id ?slot ?notes ?metadata () =
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* plate_opt = Plate.find (module Conn) plate_id in
      match plate_opt with
      | None ->
          Lwt_result.fail
            (`Not_Found (Printf.sprintf "Plate %d not found." plate_id))
      | Some (plate : plate) when plate.status = Archived ->
          Lwt_result.fail
            (`Bad_Request "Archived plates cannot be placed in storage.")
      | Some _ ->
          upsert_for_plate_tx
            (module Conn)
            ~plate_id ~storage_unit_id ?slot ?notes ?metadata ())

let delete_by_plate_id plate_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.exec delete_by_plate_id_query plate_id)

let get_by_plate_id plate_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* loc_opt = Conn.find_opt get_by_plate_id_query plate_id in
      match loc_opt with
      | None -> Lwt_result.return None
      | Some (loc : storage_location) -> (
          let* unit_opt =
            Storage_unit.find_tx (module Conn) loc.storage_unit_id
          in
          match unit_opt with
          | None -> Lwt_result.return None
          | Some unit ->
              let* path = Storage_unit.get_path_tx (module Conn) unit.id in
              let path_str = Exlab_core.Storage_location.format_path path in
              Lwt_result.return (Some (loc, unit, path, path_str))))

let get_by_unit_id unit_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows = Conn.collect_list get_by_unit_id_query unit_id in
      hydrate_placed_plates (module Conn) rows)

let get_by_sample_id sample_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows = Conn.collect_list get_by_sample_id_query sample_id in
      hydrate_sample_entries (module Conn) rows)

let get_by_strain_id ?user_id strain_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows =
        match user_id with
        | None -> Conn.collect_list get_by_strain_id_query strain_id
        | Some uid ->
            Conn.collect_list get_by_strain_id_for_user_query (strain_id, uid)
      in
      hydrate_sample_entries (module Conn) rows)

let get_by_project_samples project_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows = Conn.collect_list get_by_project_samples_query project_id in
      hydrate_sample_entries (module Conn) rows)

let contains_ci ~needle haystack =
  let h = String.lowercase_ascii haystack in
  let n_len = String.length needle in
  let h_len = String.length h in
  if n_len = 0 then true
  else if n_len > h_len then false
  else
    let rec loop i =
      if i > h_len - n_len then false
      else if String.sub h i n_len = needle then true
      else loop (i + 1)
    in
    loop 0

let get_all_filtered ?user_id ?root_unit_id ?project_id ?container_type ?search
    () =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows =
        match user_id with
        | None -> Conn.collect_list get_all_placed_query ()
        | Some uid -> Conn.collect_list get_all_placed_for_user_query uid
      in
      let* items = hydrate_placed_plates (module Conn) rows in
      let* allowed_units_opt =
        match root_unit_id with
        | None -> Lwt_result.return None
        | Some rid ->
            let* desc = Storage_unit.get_descendant_ids_tx (module Conn) rid in
            let tbl = Hashtbl.create (List.length desc) in
            List.iter (fun id -> Hashtbl.replace tbl id true) desc;
            Lwt_result.return (Some tbl)
      in
      let filtered =
        List.filter
          (fun (item : placed_plate) ->
            let unit_ok =
              match allowed_units_opt with
              | None -> true
              | Some tbl -> Hashtbl.mem tbl item.unit.id
            in
            let proj_ok =
              match project_id with
              | None -> true
              | Some pid -> item.plate.project_id = pid
            in
            let ct_ok =
              match container_type with
              | None -> true
              | Some ct -> item.plate.container_type = ct
            in
            unit_ok && proj_ok && ct_ok)
          items
      in
      match Exlab_core.String_utils.clean_option search with
      | None -> Lwt_result.return filtered
      | Some q ->
          let needle = String.lowercase_ascii q in
          let plate_ids =
            List.map (fun (it : placed_plate) -> it.plate.id) filtered
          in
          let* extra_terms =
            if plate_ids = [] then Lwt_result.return []
            else
              Conn.collect_list plate_search_terms_query
                (Utils.pg_array_string_of_ints plate_ids)
          in
          let extra_by_plate = Hashtbl.create (List.length plate_ids) in
          List.iter
            (fun (pid, txt) ->
              let prev =
                Option.value ~default:"" (Hashtbl.find_opt extra_by_plate pid)
              in
              Hashtbl.replace extra_by_plate pid (prev ^ " " ^ txt))
            extra_terms;
          let matched =
            List.filter
              (fun (it : placed_plate) ->
                let base_fields =
                  [
                    it.plate.short_id;
                    it.plate.name;
                    it.unit.short_id;
                    it.unit.name;
                    it.path_string;
                    Option.value ~default:"" it.location.slot;
                    Option.value ~default:"" it.location.notes;
                    Option.value ~default:""
                      (Hashtbl.find_opt extra_by_plate it.plate.id);
                  ]
                in
                List.exists (contains_ci ~needle) base_fields)
              filtered
          in
          Lwt_result.return matched)

let create_cryovial_and_store ~(sample : sample) ~name ?storage_unit_id ?slot
    ?notes () =
  if sample.status = Archived then
    Lwt_result.fail
      (`Bad_Request "Cannot create a cryovial for an archived sample.")
  else
    let* clean_name =
      match Exlab_core.Plate.validate_name name with
      | Ok n -> Lwt_result.return n
      | Error msg -> Lwt_result.fail (`Bad_Request msg)
    in
    let category = string_of_sample_category sample.category in
    Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
        let* plate =
          Plate.create
            (module Conn)
            ~category ~container_type:Cryovial ~name:clean_name
            ~project_id:sample.project_id ~product_id:None ~plate_format:Well_1
            ()
        in
        let* () =
          Well.update_layout_tx
            (module Conn)
            ~plate_id:plate.id
            [ ("A1", sample.id) ]
        in
        match storage_unit_id with
        | None -> Lwt_result.return (plate, None)
        | Some unit_id ->
            let* loc, unit, path, path_str =
              upsert_for_plate_tx
                (module Conn)
                ~plate_id:plate.id ~storage_unit_id:unit_id ?slot ?notes ()
            in
            let summary : plate_storage_summary =
              {
                storage_unit_id = unit.id;
                storage_unit_short_id = unit.short_id;
                storage_unit_name = unit.name;
                path = path_str;
                short_path = Exlab_core.Storage_location.format_short_path path;
                slot = loc.slot;
              }
            in
            Lwt_result.return
              ( { plate with storage = Some summary },
                Some (loc, unit, path, path_str) ))
