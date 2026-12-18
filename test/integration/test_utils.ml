open Exlab_server
(* Mock Database *)

(* * The Global Test Handler
 * * This combines all routes from your application into a single router.
 * Use this in all integration tests to ensure you are testing against 
 * the real application structure.
 *)
let routes =
  Project_routes.routes @ Result_routes.routes @ Plate_routes.routes
  @ Product_routes.routes @ Sample_routes.routes @ Well_routes.routes
  @ Strain_routes.routes @ External_db_routes.routes @ Strain_link_routes.routes
  @ User_routes.routes @ Setting_routes.routes @ Auth_routes.protected_routes
  @ Community_routes.routes @ Lookup_routes.routes @ Analysis_run_routes.routes
  @ Storage_location_routes.routes @ Analytics_routes.routes
  @ Token_routes.routes

let app =
  Dream.memory_sessions
  @@ Dream.router [ Dream.scope "/" [ Auth.auth_required ] routes ]

let make_session_app ~user_id ~role_str =
  let open Lwt.Syntax in
  let mw next_handler request =
    let* () = Dream.set_session_field request "user_role" role_str in
    let* () =
      Dream.set_session_field request "user_id" (string_of_int user_id)
    in
    next_handler request
  in
  Dream.memory_sessions @@ mw
  @@ Dream.router [ Dream.scope "/" [ Auth.auth_required ] routes ]

let mock_admin_middleware handler request =
  let open Lwt.Syntax in
  let* () = Dream.set_session_field request "user_role" "admin" in
  let* () = Dream.set_session_field request "user_id" "1" in
  handler request

let admin_app =
  Dream.memory_sessions @@ mock_admin_middleware
  @@ Dream.router [ Dream.scope "/" [ Auth.auth_required ] routes ]

let mock_user_middleware handler request =
  let open Lwt.Syntax in
  let* () = Dream.set_session_field request "user_role" "project_user" in
  let* () = Dream.set_session_field request "user_id" "2" in
  handler request

let user_app =
  Dream.memory_sessions @@ mock_user_middleware
  @@ Dream.router [ Dream.scope "/" [ Auth.auth_required ] routes ]

(* * Helper to create a properly formatted JSON POST request.
 * Reduces boilerplate in individual tests.
 *)
let json_post ~path ~body =
  let req =
    Dream.request ~method_:`POST
      ~headers:[ ("Content-Type", "application/json") ]
      ~target:path ""
  in
  Dream.set_body req body;
  req

let csv_post ~path ~body =
  let req =
    Dream.request ~method_:`POST
      ~headers:[ ("Content-Type", "text/csv") ]
      ~target:path ""
  in
  Dream.set_body req body;
  req

let csv_patch ~path ~body =
  let req =
    Dream.request ~method_:`PATCH
      ~headers:[ ("Content-Type", "text/csv") ]
      ~target:path ""
  in
  Dream.set_body req body;
  req

(* * Helper to create a properly formatted JSON GET request.
 * Reduces boilerplate in individual tests.
 *)
let json_get ~path = Dream.request ~method_:`GET ~target:path ""

let assert_json_post ~handler ~path ~body ~expected_status msg =
  let req = json_post ~path ~body in
  let response = Dream.test handler req in
  Alcotest.(check int)
    msg expected_status
    (Dream.status response |> Dream.status_to_int);
  Lwt.return response

let assert_csv_post ~handler ~path ~body ~expected_status msg =
  let req = csv_post ~path ~body in
  let response = Dream.test handler req in
  Alcotest.(check int)
    msg expected_status
    (Dream.status response |> Dream.status_to_int);
  Lwt.return response

let assert_json_get ~handler ~path ~expected_status msg =
  let req = json_get ~path in
  let response = Dream.test handler req in
  Alcotest.(check int)
    msg expected_status
    (Dream.status response |> Dream.status_to_int);
  Lwt.return response

let json_put ~path ~body =
  let req =
    Dream.request ~method_:`PUT
      ~headers:[ ("Content-Type", "application/json") ]
      ~target:path ""
  in
  Dream.set_body req body;
  req

let assert_json_put ~handler ~path ~body ~expected_status msg =
  let req = json_put ~path ~body in
  let response = Dream.test handler req in
  Alcotest.(check int)
    msg expected_status
    (Dream.status response |> Dream.status_to_int);
  Lwt.return response

let json_patch ~path ~body =
  let req =
    Dream.request ~method_:`PATCH
      ~headers:[ ("Content-Type", "application/json") ]
      ~target:path ""
  in
  Dream.set_body req body;
  req

let assert_json_patch ~handler ~path ~body ~expected_status msg =
  let req = json_patch ~path ~body in
  let response = Dream.test handler req in
  Alcotest.(check int)
    msg expected_status
    (Dream.status response |> Dream.status_to_int);
  Lwt.return response

let json_delete ~path =
  Dream.request ~method_:`DELETE
    ~headers:[ ("Content-Type", "application/json") ]
    ~target:path ""

let assert_json_delete ~handler ~path ~expected_status msg =
  let req = json_delete ~path in
  let response = Dream.test handler req in
  Alcotest.(check int)
    msg expected_status
    (Dream.status response |> Dream.status_to_int);
  Lwt.return response

let create_scoped_user ~prefix ~role_str =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let suffix =
    Printf.sprintf "%d_%d"
      (int_of_float (Unix.gettimeofday () *. 1000.0))
      (Random.int 1000000)
  in
  let email = Printf.sprintf "%s_%s@exlab.com" prefix suffix in
  let* res =
    assert_json_post ~handler:admin_app ~path:"/api/v1/users"
      ~body:
        (Printf.sprintf {|{"email": %S, "password": "password123", "role": %S}|}
           email role_str)
      ~expected_status:201 ("Create user " ^ prefix)
  in
  let* s = Dream.body res in
  let uid = Yojson.Safe.from_string s |> member "id" |> to_int in
  Lwt.return (email, make_session_app ~user_id:uid ~role_str)

(* --- Per-Test Database Isolation & Cleanup via Lwt.finalize --- *)

(** All entity tables keyed by a monotonic [SERIAL id], ordered child-first so
    [DELETE FROM <table> WHERE id > $max_id] respects every foreign key
    constraint (including [ON DELETE RESTRICT] edges). *)
let cleanup_tables =
  [
    "storage_locations";
    "storage_units";
    "result_values";
    "wells";
    "analysis_runs";
    "plates";
    "samples";
    "project_users";
    "projects";
    "products";
    "result_definitions";
    "result_categories";
    "strain_external_links";
    "community_external_links";
    "community_members";
    "communities";
    "strains";
    "external_db_definitions";
    "api_tokens";
    "users";
  ]

(** Non-high-water-mark tables explicitly handled by snapshot/restore or static
    migration bookkeeping. *)
let snapshot_tables =
  [ "schema_migrations"; "short_id_counters"; "system_settings" ]

let list_public_tables_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (unit ->* string)
    "SELECT table_name::text FROM information_schema.tables WHERE table_schema \
     = 'public' AND table_type = 'BASE TABLE' ORDER BY table_name"

let all_max_ids_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  let sql =
    cleanup_tables
    |> List.map (fun tbl ->
        Printf.sprintf
          "SELECT '%s'::text AS tbl, COALESCE(MAX(id), 0)::int AS max_id FROM \
           %s"
          tbl tbl)
    |> String.concat " UNION ALL "
  in
  (unit ->* t2 string int) sql

let clear_new_storage_unit_parents_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (int ->. unit) "UPDATE storage_units SET parent_id = NULL WHERE id > ?"

let delete_queries =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  List.map
    (fun tbl ->
      (tbl, (int ->. unit) (Printf.sprintf "DELETE FROM %s WHERE id > ?" tbl)))
    cleanup_tables

let list_counters_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (unit ->* t3 string int int)
    "SELECT scope, scope_id, last_value FROM short_id_counters ORDER BY scope, \
     scope_id"

let delete_counter_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (t2 string int ->. unit)
    "DELETE FROM short_id_counters WHERE scope = ? AND scope_id = ?"

let upsert_counter_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (t3 string int int ->. unit)
    "INSERT INTO short_id_counters (scope, scope_id, last_value) VALUES (?, ?, \
     ?) ON CONFLICT (scope, scope_id) DO UPDATE SET last_value = \
     EXCLUDED.last_value"

let list_settings_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (unit ->* t4 string string (option string) float)
    "SELECT key, value::text, description, updated_at FROM system_settings \
     ORDER BY key"

let delete_setting_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (string ->. unit) "DELETE FROM system_settings WHERE key = ?"

let upsert_setting_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (t4 string string (option string) float ->. unit)
    "INSERT INTO system_settings (key, value, description, updated_at) VALUES \
     (?, ?::jsonb, ?, ?) ON CONFLICT (key) DO UPDATE SET value = \
     EXCLUDED.value, description = EXCLUDED.description, updated_at = \
     EXCLUDED.updated_at"

let list_sequences_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (unit ->* t2 string (option int64))
    "SELECT sequencename::text, last_value FROM pg_sequences WHERE schemaname \
     = 'public' ORDER BY sequencename"

let setval_query =
  let open Caqti_request.Infix in
  let open Caqti_type.Std in
  (t3 string int64 bool ->! int64) "SELECT setval(?, ?, ?)"

type db_snapshot = {
  max_ids : (string * int) list;
  counters : (string * int * int) list;
  settings : (string * string * string option * float) list;
  sequences : (string * int64 option) list;
}

let unwrap_db_exn context = function
  | Ok v -> v
  | Error err ->
      failwith (Printf.sprintf "%s failed: %s" context (Caqti_error.show err))

let verify_cleanup_table_coverage () =
  let open Lwt_result.Syntax in
  let tables =
    Lwt_main.run
      (Exlab_storage.Db.request (fun (module Conn : Caqti_lwt.CONNECTION) ->
           let* rows = Conn.collect_list list_public_tables_query () in
           Lwt_result.return rows))
    |> unwrap_db_exn "verify_cleanup_table_coverage"
  in
  let known = cleanup_tables @ snapshot_tables in
  let uncovered = List.filter (fun t -> not (List.mem t known)) tables in
  if uncovered <> [] then
    failwith
      (Printf.sprintf
         "Uncovered public table(s) in Test_utils.cleanup_tables: [%s]. Add \
          them in FK-safe child-before-parent order."
         (String.concat ", " uncovered))

let snapshot_db_tx (module Conn : Caqti_lwt.CONNECTION) =
  let open Lwt_result.Syntax in
  let* max_ids = Conn.collect_list all_max_ids_query () in
  let* counters = Conn.collect_list list_counters_query () in
  let* settings = Conn.collect_list list_settings_query () in
  let* sequences = Conn.collect_list list_sequences_query () in
  Lwt_result.return { max_ids; counters; settings; sequences }

let snapshot_db () =
  Lwt_main.run (Exlab_storage.Db.request snapshot_db_tx)
  |> unwrap_db_exn "snapshot_db"

let restore_db snap =
  let open Lwt_result.Syntax in
  Lwt_main.run
    (Exlab_storage.Db.transaction (fun (module Conn : Caqti_lwt.CONNECTION) ->
         let* cur = snapshot_db_tx (module Conn) in
         let cur_max_tbl = Hashtbl.create (List.length cur.max_ids) in
         List.iter
           (fun (tbl, m) -> Hashtbl.replace cur_max_tbl tbl m)
           cur.max_ids;
         let snap_max_tbl = Hashtbl.create (List.length snap.max_ids) in
         List.iter
           (fun (tbl, m) -> Hashtbl.replace snap_max_tbl tbl m)
           snap.max_ids;

         (* 1. Delete rows inserted during the test in strict child -> parent FK order *)
         let* () =
           List.fold_left
             (fun acc (tbl, del_query) ->
               let* () = acc in
               let snap_max =
                 Option.value ~default:0 (Hashtbl.find_opt snap_max_tbl tbl)
               in
               let cur_max =
                 Option.value ~default:0 (Hashtbl.find_opt cur_max_tbl tbl)
               in
               if cur_max > snap_max then
                 let* () =
                   if String.equal tbl "storage_units" then
                     Conn.exec clear_new_storage_unit_parents_query snap_max
                   else Lwt_result.return ()
                 in
                 Conn.exec del_query snap_max
               else Lwt_result.return ())
             (Lwt_result.return ()) delete_queries
         in

         (* 2. Surgically restore short_id_counters if any counter changed *)
         let* () =
           if cur.counters = snap.counters then Lwt_result.return ()
           else
             let snap_tbl = Hashtbl.create (List.length snap.counters) in
             List.iter
               (fun (sc, sid, v) -> Hashtbl.replace snap_tbl (sc, sid) v)
               snap.counters;
             let cur_tbl = Hashtbl.create (List.length cur.counters) in
             List.iter
               (fun (sc, sid, v) -> Hashtbl.replace cur_tbl (sc, sid) v)
               cur.counters;
             let* () =
               List.fold_left
                 (fun acc (sc, sid, _) ->
                   let* () = acc in
                   if Hashtbl.mem snap_tbl (sc, sid) then Lwt_result.return ()
                   else Conn.exec delete_counter_query (sc, sid))
                 (Lwt_result.return ()) cur.counters
             in
             List.fold_left
               (fun acc (sc, sid, v) ->
                 let* () = acc in
                 match Hashtbl.find_opt cur_tbl (sc, sid) with
                 | Some cur_v when cur_v = v -> Lwt_result.return ()
                 | _ -> Conn.exec upsert_counter_query (sc, sid, v))
               (Lwt_result.return ()) snap.counters
         in

         (* 3. Surgically restore system_settings if any key was added, removed, or modified *)
         let* () =
           if cur.settings = snap.settings then Lwt_result.return ()
           else
             let snap_tbl = Hashtbl.create (List.length snap.settings) in
             List.iter
               (fun (k, v, d, ts) -> Hashtbl.replace snap_tbl k (v, d, ts))
               snap.settings;
             let cur_tbl = Hashtbl.create (List.length cur.settings) in
             List.iter
               (fun (k, v, d, ts) -> Hashtbl.replace cur_tbl k (v, d, ts))
               cur.settings;
             let* () =
               List.fold_left
                 (fun acc (k, _, _, _) ->
                   let* () = acc in
                   if Hashtbl.mem snap_tbl k then Lwt_result.return ()
                   else Conn.exec delete_setting_query k)
                 (Lwt_result.return ()) cur.settings
             in
             List.fold_left
               (fun acc (k, v, d, ts) ->
                 let* () = acc in
                 match Hashtbl.find_opt cur_tbl k with
                 | Some cur_row when cur_row = (v, d, ts) ->
                     Lwt_result.return ()
                 | _ -> Conn.exec upsert_setting_query (k, v, d, ts))
               (Lwt_result.return ()) snap.settings
         in

         (* 4. Reset SERIAL sequences back to their pre-test last_value *)
         let cur_seq_tbl = Hashtbl.create (List.length cur.sequences) in
         List.iter
           (fun (name, v) -> Hashtbl.replace cur_seq_tbl name v)
           cur.sequences;
         List.fold_left
           (fun acc (seq_name, snap_val) ->
             let* () = acc in
             match Hashtbl.find_opt cur_seq_tbl seq_name with
             | Some cur_val when cur_val = snap_val -> Lwt_result.return ()
             | _ ->
                 let qualified = "public." ^ seq_name in
                 let v, is_called =
                   match snap_val with
                   | Some n -> (n, true)
                   | None -> (1L, false)
                 in
                 let* _ = Conn.find setval_query (qualified, v, is_called) in
                 Lwt_result.return ())
           (Lwt_result.return ()) snap.sequences))
  |> unwrap_db_exn "restore_db"

(** [with_db_cleanup f] snapshots the database state before running [f ()] and
    unconditionally restores it in an [Lwt.finalize] handler on both pass and
    failure. *)
let with_db_cleanup f =
  let snap = snapshot_db () in
  Lwt.finalize f (fun () ->
      restore_db snap;
      Lwt.return_unit)

(** Wraps every test case in an [Alcotest_lwt] suite with {!with_db_cleanup}. *)
let wrap_suite_with_cleanup (suite_name, cases) =
  ( suite_name,
    List.map
      (fun (name, speed, fn) ->
        (name, speed, fun () -> with_db_cleanup (fun () -> fn ())))
      cases )
