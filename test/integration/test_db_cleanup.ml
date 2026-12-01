(* Integration tests verifying that Test_utils.with_db_cleanup (Lwt.finalize)
   restores entity tables, short_id_counters, system_settings, and PostgreSQL
   sequences cleanly on both pass and failure. *)

let handler = Test_utils.admin_app

let snapshot_fingerprint () =
  let snap = Test_utils.snapshot_db () in
  (snap.max_ids, snap.counters, snap.settings, snap.sequences)

let mutate_db_state ~tag =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let* proj_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
      ~body:
        (Printf.sprintf {|{"name": "%s Cleanup Proj", "status": "Active"}|} tag)
      ~expected_status:201 "Create project inside cleanup sandbox"
  in
  let* proj_body = Dream.body proj_res in
  let proj_id = Yojson.Safe.from_string proj_body |> member "id" |> to_int in
  let* _ =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/plates"
      ~body:
        (Printf.sprintf
           {|{"name": "%s Cleanup Plate", "project_id": %d, "plate_format": "96-well"}|}
           tag proj_id)
      ~expected_status:201 "Create plate inside cleanup sandbox"
  in
  let* lab_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
      ~body:(Printf.sprintf {|{"name": "%s Lab", "unit_type": "Lab"}|} tag)
      ~expected_status:201 "Create Lab storage unit inside cleanup sandbox"
  in
  let* lab_body = Dream.body lab_res in
  let lab_id = Yojson.Safe.from_string lab_body |> member "id" |> to_int in
  let* _ =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
      ~body:
        (Printf.sprintf
           {|{"name": "%s Freezer", "unit_type": "Freezer", "parent_id": %d}|}
           tag lab_id)
      ~expected_status:201 "Create nested Freezer inside cleanup sandbox"
  in
  let* _ =
    Test_utils.assert_json_put ~handler ~path:"/api/v1/settings/strain_domains"
      ~body:{|{"value": ["Fungi", "CleanupTempDomain"]}|} ~expected_status:204
      "Mutate system_settings inside cleanup sandbox"
  in
  Lwt.return ()

let test_cleanup_restores_state_on_success _switch () =
  let open Lwt.Syntax in
  let before = snapshot_fingerprint () in
  let* () =
    Test_utils.with_db_cleanup (fun () -> mutate_db_state ~tag:"PassSandbox")
  in
  let after = snapshot_fingerprint () in
  Alcotest.(check bool)
    "Database rows, counters, settings, and sequences match pre-test snapshot \
     on success"
    true (before = after);
  Lwt.return ()

let test_cleanup_restores_state_on_failure _switch () =
  let open Lwt.Syntax in
  let exception Deliberate_async_failure in
  let exception Deliberate_sync_failure in
  let before = snapshot_fingerprint () in
  let* caught_async =
    Lwt.catch
      (fun () ->
        let* () =
          Test_utils.with_db_cleanup (fun () ->
              let* () = mutate_db_state ~tag:"FailAsyncSandbox" in
              Lwt.fail Deliberate_async_failure)
        in
        Lwt.return false)
      (function
        | Deliberate_async_failure -> Lwt.return true | exn -> Lwt.fail exn)
  in
  Alcotest.(check bool) "Lwt.finalize re-raises async failure" true caught_async;
  Alcotest.(check bool)
    "Database matches pre-test snapshot after async failure" true
    (before = snapshot_fingerprint ());

  let* caught_sync =
    Lwt.catch
      (fun () ->
        let* () =
          Test_utils.with_db_cleanup (fun () ->
              let* () = mutate_db_state ~tag:"FailSyncSandbox" in
              raise Deliberate_sync_failure)
        in
        Lwt.return false)
      (function
        | Deliberate_sync_failure -> Lwt.return true | exn -> Lwt.fail exn)
  in
  Alcotest.(check bool)
    "Lwt.finalize re-raises synchronous failure (e.g. Alcotest assertion)" true
    caught_sync;
  Alcotest.(check bool)
    "Database matches pre-test snapshot after synchronous failure" true
    (before = snapshot_fingerprint ());
  Lwt.return ()

let suite =
  [
    ( "Test DB Cleanup",
      [
        Alcotest_lwt.test_case "Lwt.finalize restores DB state on success"
          `Quick test_cleanup_restores_state_on_success;
        Alcotest_lwt.test_case "Lwt.finalize restores DB state on failure"
          `Quick test_cleanup_restores_state_on_failure;
      ] );
  ]
