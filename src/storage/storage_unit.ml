(** PostgreSQL storage operations for hierarchical physical storage units. *)

open Exlab_core.Types
open Lwt_result.Syntax
open Caqti_request.Infix
open Caqti_type.Std

let select_fields =
  "id, uid, short_id, name, unit_type, parent_id, parent_slot, layout_kind, \
   layout_rows, layout_cols, notes, metadata::text, created_at, updated_at"

let unit_t =
  let encode (u : storage_unit) =
    let metadata_str = Option.map Yojson.Safe.to_string u.metadata in
    Ok
      ( ( u.id,
          u.uid,
          u.short_id,
          u.name,
          string_of_storage_unit_type u.unit_type,
          u.parent_id,
          u.parent_slot ),
        ( string_of_storage_layout_kind u.layout_kind,
          u.layout_rows,
          u.layout_cols,
          u.notes,
          metadata_str,
          u.created_at,
          u.updated_at ) )
  in
  let decode
      ( (id, uid, short_id, name, unit_type_str, parent_id, parent_slot),
        ( layout_kind_str,
          layout_rows,
          layout_cols,
          notes,
          metadata_str,
          created_at,
          updated_at ) ) =
    match
      ( storage_unit_type_of_string unit_type_str,
        storage_layout_kind_of_string layout_kind_str )
    with
    | Error e, _ | _, Error e -> Error e
    | Ok unit_type, Ok layout_kind ->
        let metadata = Option.map Yojson.Safe.from_string metadata_str in
        Ok
          {
            id;
            uid;
            short_id;
            name;
            unit_type;
            parent_id;
            parent_slot;
            layout_kind;
            layout_rows;
            layout_cols;
            notes;
            metadata;
            created_at;
            updated_at;
          }
  in
  let rep =
    t2
      (t7 int string string string string (option int) (option string))
      (t7 string (option int) (option int) (option string) (option string) float
         float)
  in
  Caqti_type.custom ~encode ~decode rep

let path_node_t =
  let encode (n : storage_path_node) =
    Ok (n.id, n.short_id, n.name, string_of_storage_unit_type n.unit_type)
  in
  let decode (id, short_id, name, unit_type_str) =
    match storage_unit_type_of_string unit_type_str with
    | Ok unit_type -> Ok { id; short_id; name; unit_type }
    | Error e -> Error e
  in
  Caqti_type.custom ~encode ~decode (t4 int string string string)

let get_all_query =
  (unit ->* unit_t)
    (Printf.sprintf "SELECT %s FROM storage_units ORDER BY id ASC" select_fields)

let get_by_id_query =
  (int ->? unit_t)
    (Printf.sprintf "SELECT %s FROM storage_units WHERE id = ?" select_fields)

let get_by_uid_query =
  (string ->? unit_t)
    (Printf.sprintf "SELECT %s FROM storage_units WHERE uid = ?" select_fields)

let get_by_short_id_query =
  (string ->? unit_t)
    (Printf.sprintf
       "SELECT %s FROM storage_units WHERE UPPER(short_id) = UPPER(?)"
       select_fields)

let get_root_children_query =
  (unit ->* unit_t)
    (Printf.sprintf
       "SELECT %s FROM storage_units WHERE parent_id IS NULL ORDER BY id ASC"
       select_fields)

let get_children_query =
  (int ->* unit_t)
    (Printf.sprintf
       "SELECT %s FROM storage_units WHERE parent_id = ? ORDER BY id ASC"
       select_fields)

let get_path_query =
  (int ->* path_node_t)
    {|
      WITH RECURSIVE ancestors AS (
        SELECT id, short_id, name, unit_type, parent_id, 0 AS depth
        FROM storage_units
        WHERE id = ?
        UNION ALL
        SELECT p.id, p.short_id, p.name, p.unit_type, p.parent_id, a.depth + 1
        FROM storage_units p
        JOIN ancestors a ON p.id = a.parent_id
        WHERE a.depth < 32
      )
      SELECT id, short_id, name, unit_type
      FROM ancestors
      ORDER BY depth DESC
    |}

let find_child_occupant_query =
  (t4 int string (option int) (option int) ->? t2 string string)
    "SELECT short_id, name FROM storage_units WHERE parent_id = ? AND \
     UPPER(parent_slot) = UPPER(?) AND (?::int IS NULL OR id <> ?) LIMIT 1"

let find_plate_occupant_query =
  (t4 int string (option int) (option int) ->? t2 string string)
    "SELECT p.short_id, p.name FROM storage_locations sl INNER JOIN plates p \
     ON p.id = sl.plate_id WHERE sl.storage_unit_id = ? AND UPPER(sl.slot) = \
     UPPER(?) AND (?::int IS NULL OR sl.plate_id <> ?) LIMIT 1"

let get_placed_plate_slots_query =
  (int ->* t3 string string (option string))
    "SELECT p.short_id, p.name, sl.slot FROM storage_locations sl INNER JOIN \
     plates p ON p.id = sl.plate_id WHERE sl.storage_unit_id = ?"

let count_children_query =
  (int ->! int) "SELECT COUNT(*) FROM storage_units WHERE parent_id = ?"

let count_plates_query =
  (int ->! int)
    "SELECT COUNT(*) FROM storage_locations WHERE storage_unit_id = ?"

let all_child_counts_query =
  (unit ->* t2 int int)
    "SELECT parent_id, COUNT(*) FROM storage_units WHERE parent_id IS NOT NULL \
     GROUP BY parent_id"

let all_plate_counts_query =
  (unit ->* t2 int int)
    "SELECT storage_unit_id, COUNT(*) FROM storage_locations GROUP BY \
     storage_unit_id"

let insert_query =
  (t2
     (t6 string string string string (option int) (option string))
     (t6 string (option int) (option int) (option string) (option string) float)
  ->! unit_t)
    (Printf.sprintf
       "INSERT INTO storage_units (uid, short_id, name, unit_type, parent_id, \
        parent_slot, layout_kind, layout_rows, layout_cols, notes, metadata, \
        created_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?::jsonb, ?) \
        RETURNING %s"
       select_fields)

let update_query =
  (t2
     (t6 string string (option int) (option string) string (option int))
     (t4 (option int) (option string) (option string) int)
  ->! unit_t)
    (Printf.sprintf
       "UPDATE storage_units SET name = ?, unit_type = ?, parent_id = ?, \
        parent_slot = ?, layout_kind = ?, layout_rows = ?, layout_cols = ?, \
        notes = ?, metadata = ?::jsonb WHERE id = ? RETURNING %s"
       select_fields)

let delete_query = (int ->. unit) "DELETE FROM storage_units WHERE id = ?"

let build_paths_map units =
  let by_id = Hashtbl.create (List.length units) in
  List.iter (fun (u : storage_unit) -> Hashtbl.replace by_id u.id u) units;
  let compute_path (u : storage_unit) =
    let rec walk acc depth (cur : storage_unit) =
      if depth > 32 then acc
      else
        let node : storage_path_node =
          {
            id = cur.id;
            short_id = cur.short_id;
            name = cur.name;
            unit_type = cur.unit_type;
          }
        in
        let next_acc = node :: acc in
        match cur.parent_id with
        | None -> next_acc
        | Some pid -> (
            match Hashtbl.find_opt by_id pid with
            | Some parent -> walk next_acc (depth + 1) parent
            | None -> next_acc)
    in
    walk [] 0 u
  in
  let result = Hashtbl.create (List.length units) in
  List.iter
    (fun (u : storage_unit) ->
      let path = compute_path u in
      let path_str = Exlab_core.Storage_location.format_path path in
      Hashtbl.replace result u.id (u, path, path_str))
    units;
  result

let get_all_paths_map_tx (module Conn : Caqti_lwt.CONNECTION) =
  let* units = Conn.collect_list get_all_query () in
  Lwt_result.return (build_paths_map units)

let get_descendant_ids_tx (module Conn : Caqti_lwt.CONNECTION) root_id =
  let* units = Conn.collect_list get_all_query () in
  let children_map : (int, int list) Hashtbl.t = Hashtbl.create 32 in
  List.iter
    (fun (u : storage_unit) ->
      match u.parent_id with
      | Some pid ->
          let prev =
            Option.value ~default:[] (Hashtbl.find_opt children_map pid)
          in
          Hashtbl.replace children_map pid (u.id :: prev)
      | None -> ())
    units;
  let visited = Hashtbl.create 32 in
  let rec dfs acc = function
    | [] -> acc
    | id :: rest ->
        if Hashtbl.mem visited id then dfs acc rest
        else (
          Hashtbl.replace visited id true;
          let kids =
            Option.value ~default:[] (Hashtbl.find_opt children_map id)
          in
          dfs (id :: acc) (kids @ rest))
  in
  Lwt_result.return (dfs [] [ root_id ])

let check_slot_available_tx (module Conn : Caqti_lwt.CONNECTION) ~unit_id ~slot
    ?exclude_unit_id ?exclude_plate_id () =
  let* child_occ =
    Conn.find_opt find_child_occupant_query
      (unit_id, slot, exclude_unit_id, exclude_unit_id)
  in
  match child_occ with
  | Some (short_id, name) ->
      Lwt_result.fail
        (`Conflict
           (Printf.sprintf "Slot '%s' is already occupied by %s (%s)." slot
              short_id name))
  | None -> (
      let* plate_occ =
        Conn.find_opt find_plate_occupant_query
          (unit_id, slot, exclude_plate_id, exclude_plate_id)
      in
      match plate_occ with
      | Some (short_id, name) ->
          Lwt_result.fail
            (`Conflict
               (Printf.sprintf "Slot '%s' is already occupied by %s (%s)." slot
                  short_id name))
      | None -> Lwt_result.return ())

let find_tx (module Conn : Caqti_lwt.CONNECTION) id =
  Conn.find_opt get_by_id_query id

let get_path_tx (module Conn : Caqti_lwt.CONNECTION) id =
  Conn.collect_list get_path_query id

let sort_units_naturally units =
  List.stable_sort
    (fun (a : storage_unit) (b : storage_unit) ->
      let rank_cmp =
        Int.compare
          (Exlab_core.Storage_location.unit_type_rank a.unit_type)
          (Exlab_core.Storage_location.unit_type_rank b.unit_type)
      in
      if rank_cmp <> 0 then rank_cmp
      else
        let slot_cmp =
          match (a.parent_slot, b.parent_slot) with
          | Some sa, Some sb -> Exlab_core.String_utils.natural_compare sa sb
          | Some _, None -> -1
          | None, Some _ -> 1
          | None, None -> 0
        in
        if slot_cmp <> 0 then slot_cmp
        else Exlab_core.String_utils.natural_compare a.name b.name)
    units

let get_all () =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows = Conn.collect_list get_all_query () in
      Lwt_result.return (sort_units_naturally rows))

let get_by_id id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.find_opt get_by_id_query id)

let get_by_uid uid =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.find_opt get_by_uid_query uid)

let get_by_short_id short_id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.find_opt get_by_short_id_query short_id)

let get_children parent_id_opt =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* rows =
        match parent_id_opt with
        | None -> Conn.collect_list get_root_children_query ()
        | Some pid -> Conn.collect_list get_children_query pid
      in
      Lwt_result.return (sort_units_naturally rows))

let get_path id =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      Conn.collect_list get_path_query id)

let get_all_with_counts () =
  Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* units = Conn.collect_list get_all_query () in
      let* child_counts = Conn.collect_list all_child_counts_query () in
      let* plate_counts = Conn.collect_list all_plate_counts_query () in
      let child_tbl = Hashtbl.create (List.length child_counts) in
      List.iter (fun (pid, c) -> Hashtbl.replace child_tbl pid c) child_counts;
      let plate_tbl = Hashtbl.create (List.length plate_counts) in
      List.iter (fun (uid, c) -> Hashtbl.replace plate_tbl uid c) plate_counts;
      let paths_map = build_paths_map units in
      let enriched =
        sort_units_naturally units
        |> List.map (fun (u : storage_unit) ->
            let _, path, path_str = Hashtbl.find paths_map u.id in
            let n_children =
              Option.value ~default:0 (Hashtbl.find_opt child_tbl u.id)
            in
            let n_plates =
              Option.value ~default:0 (Hashtbl.find_opt plate_tbl u.id)
            in
            (u, path, path_str, n_children, n_plates))
      in
      Lwt_result.return enriched)

let validate_parent_and_slot (module Conn : Caqti_lwt.CONNECTION)
    ?exclude_unit_id ~child_type ~parent_id ~parent_slot () =
  match parent_id with
  | None -> (
      match
        Exlab_core.Storage_location.validate_hierarchy ~parent_type:None
          ~child_type
      with
      | Error msg -> Lwt_result.fail (`Bad_Request msg)
      | Ok () -> Lwt_result.return None)
  | Some pid -> (
      let* parent_opt = Conn.find_opt get_by_id_query pid in
      match parent_opt with
      | None ->
          Lwt_result.fail
            (`Not_Found (Printf.sprintf "Parent storage unit %d not found." pid))
      | Some parent -> (
          let* () =
            match
              Exlab_core.Storage_location.validate_hierarchy
                ~parent_type:(Some parent.unit_type) ~child_type
            with
            | Ok () -> Lwt_result.return ()
            | Error msg -> Lwt_result.fail (`Bad_Request msg)
          in
          let* normalized_slot =
            match
              Exlab_core.Storage_location.normalize_slot ~unit:parent
                parent_slot
            with
            | Ok s -> Lwt_result.return s
            | Error msg -> Lwt_result.fail (`Bad_Request msg)
          in
          match normalized_slot with
          | None -> Lwt_result.return None
          | Some slot ->
              let* () =
                check_slot_available_tx
                  (module Conn)
                  ~unit_id:parent.id ~slot ?exclude_unit_id ()
              in
              Lwt_result.return (Some slot)))

let create ~name ~unit_type ?parent_id ?parent_slot ~layout_kind ?layout_rows
    ?layout_cols ?notes ?metadata () =
  let* clean_name =
    match Exlab_core.Storage_location.validate_unit_name name with
    | Ok n -> Lwt_result.return n
    | Error msg -> Lwt_result.fail (`Bad_Request msg)
  in
  let* valid_rows, valid_cols =
    match
      Exlab_core.Storage_location.validate_layout ~layout_kind ~layout_rows
        ~layout_cols
    with
    | Ok dims -> Lwt_result.return dims
    | Error msg -> Lwt_result.fail (`Bad_Request msg)
  in
  let clean_notes = Exlab_core.String_utils.clean_option notes in
  let metadata_str = Option.map Yojson.Safe.to_string metadata in
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* valid_parent_slot =
        validate_parent_and_slot
          (module Conn)
          ~child_type:unit_type ~parent_id ~parent_slot ()
      in
      let* seq =
        Short_id_counter.reserve
          (module Conn)
          ~scope:Short_id_counter.Storage_unit ~scope_id:0 ~count:1
      in
      let short_id = Exlab_core.Storage_location.generate_short_id ~seq in
      let uid = Utils.make_uuid () in
      let created_at = Unix.time () in
      Conn.find insert_query
        ( ( uid,
            short_id,
            clean_name,
            string_of_storage_unit_type unit_type,
            parent_id,
            valid_parent_slot ),
          ( string_of_storage_layout_kind layout_kind,
            valid_rows,
            valid_cols,
            clean_notes,
            metadata_str,
            created_at ) ))

let update ~id ~name ~unit_type ?parent_id ?parent_slot ~layout_kind
    ?layout_rows ?layout_cols ?notes ?metadata () =
  let* clean_name =
    match Exlab_core.Storage_location.validate_unit_name name with
    | Ok n -> Lwt_result.return n
    | Error msg -> Lwt_result.fail (`Bad_Request msg)
  in
  let* valid_rows, valid_cols =
    match
      Exlab_core.Storage_location.validate_layout ~layout_kind ~layout_rows
        ~layout_cols
    with
    | Ok dims -> Lwt_result.return dims
    | Error msg -> Lwt_result.fail (`Bad_Request msg)
  in
  let clean_notes = Exlab_core.String_utils.clean_option notes in
  let metadata_str = Option.map Yojson.Safe.to_string metadata in
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* existing_opt = Conn.find_opt get_by_id_query id in
      match existing_opt with
      | None ->
          Lwt_result.fail
            (`Not_Found (Printf.sprintf "Storage unit %d not found." id))
      | Some existing ->
          (* Prevent self-parenting and ancestor cycles *)
          let* () =
            match parent_id with
            | None -> Lwt_result.return ()
            | Some pid when pid = id ->
                Lwt_result.fail
                  (`Bad_Request "A storage unit cannot be its own parent.")
            | Some pid ->
                let* parent_ancestors = get_path_tx (module Conn) pid in
                if
                  List.exists
                    (fun (n : storage_path_node) -> n.id = id)
                    parent_ancestors
                then
                  Lwt_result.fail
                    (`Bad_Request
                       "Cannot move a storage unit into one of its own \
                        descendants.")
                else Lwt_result.return ()
          in
          let* valid_parent_slot =
            validate_parent_and_slot
              (module Conn)
              ~exclude_unit_id:id ~child_type:unit_type ~parent_id ~parent_slot
              ()
          in
          let candidate : storage_unit =
            {
              existing with
              name = clean_name;
              unit_type;
              parent_id;
              parent_slot = valid_parent_slot;
              layout_kind;
              layout_rows = valid_rows;
              layout_cols = valid_cols;
            }
          in
          (* Ensure existing direct children remain valid under new type & layout *)
          let* children = Conn.collect_list get_children_query id in
          let* () =
            Lwt_list.fold_left_s
              (fun acc (child : storage_unit) ->
                match acc with
                | Error _ as e -> Lwt.return e
                | Ok () -> (
                    match
                      Exlab_core.Storage_location.validate_hierarchy
                        ~parent_type:(Some unit_type)
                        ~child_type:child.unit_type
                    with
                    | Error msg -> Lwt_result.fail (`Conflict msg)
                    | Ok () -> (
                        match
                          Exlab_core.Storage_location.normalize_slot
                            ~unit:candidate child.parent_slot
                        with
                        | Ok _ -> Lwt_result.return ()
                        | Error msg ->
                            Lwt_result.fail
                              (`Conflict
                                 (Printf.sprintf
                                    "Child unit %s (%s) conflicts with new \
                                     layout: %s"
                                    child.short_id child.name msg)))))
              (Ok ()) children
          in
          (* Ensure existing stored containers remain valid under new type & layout *)
          let* placed_plates =
            Conn.collect_list get_placed_plate_slots_query id
          in
          let* () =
            if
              placed_plates <> []
              && not (Exlab_core.Storage_location.can_hold_containers unit_type)
            then
              Lwt_result.fail
                (`Conflict
                   "Cannot change unit type to Lab while plates or cryovials \
                    are stored inside it.")
            else
              Lwt_list.fold_left_s
                (fun acc (p_short, p_name, slot_opt) ->
                  match acc with
                  | Error _ as e -> Lwt.return e
                  | Ok () -> (
                      match
                        Exlab_core.Storage_location.normalize_slot
                          ~unit:candidate slot_opt
                      with
                      | Ok _ -> Lwt_result.return ()
                      | Error msg ->
                          Lwt_result.fail
                            (`Conflict
                               (Printf.sprintf
                                  "Stored container %s (%s) conflicts with new \
                                   layout: %s"
                                  p_short p_name msg))))
                (Ok ()) placed_plates
          in
          Conn.find update_query
            ( ( clean_name,
                string_of_storage_unit_type unit_type,
                parent_id,
                valid_parent_slot,
                string_of_storage_layout_kind layout_kind,
                valid_rows ),
              (valid_cols, clean_notes, metadata_str, id) ))

let delete id =
  Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
      let* existing_opt = Conn.find_opt get_by_id_query id in
      match existing_opt with
      | None ->
          Lwt_result.fail
            (`Not_Found (Printf.sprintf "Storage unit %d not found." id))
      | Some _ ->
          let* n_children = Conn.find count_children_query id in
          if n_children > 0 then
            Lwt_result.fail
              (`Conflict
                 "Cannot delete storage unit while it still contains child \
                  units. Move or remove them first.")
          else
            let* n_plates = Conn.find count_plates_query id in
            if n_plates > 0 then
              Lwt_result.fail
                (`Conflict
                   "Cannot delete storage unit while plates or cryovials are \
                    still stored in it. Remove or move them first.")
            else Conn.exec delete_query id)
