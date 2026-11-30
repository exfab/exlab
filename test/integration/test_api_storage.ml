(* Integration tests for Physical Storage Units, Container Placements,
   1-Step Cryovials, Project Isolation, and Archive Slot Release. *)

let handler = Test_utils.admin_app

let unique_tag prefix =
  Printf.sprintf "%s_%d_%d" prefix
    (int_of_float (Unix.gettimeofday () *. 1000.0))
    (Random.int 1000000)

let with_storage_cleanup body =
  let created_units = ref [] in
  let created_plates = ref [] in
  let track_unit id =
    created_units := id :: !created_units;
    id
  in
  let track_plate id =
    created_plates := id :: !created_plates;
    id
  in
  Lwt.finalize
    (fun () -> body ~track_unit ~track_plate)
    (fun () ->
      let open Lwt.Syntax in
      let* () =
        Lwt_list.iter_s
          (fun pid ->
            let req =
              Test_utils.json_delete
                ~path:(Printf.sprintf "/api/v1/plates/%d/storage" pid)
            in
            let _ = Dream.test handler req in
            Lwt.return ())
          !created_plates
      in
      Lwt_list.iter_s
        (fun uid ->
          let req =
            Test_utils.json_delete
              ~path:(Printf.sprintf "/api/v1/storage-units/%d" uid)
          in
          let _ = Dream.test handler req in
          Lwt.return ())
        !created_units)

let test_storage_hierarchy_permissions_and_lookup _switch () =
  with_storage_cleanup (fun ~track_unit ~track_plate:_ ->
      let open Lwt.Syntax in
      let open Yojson.Safe.Util in
      let tag = unique_tag "StorHier" in

      let* _, proj_user_app =
        Test_utils.create_scoped_user ~prefix:"stor_user"
          ~role_str:"project_user"
      in

      (* 1. project_user cannot create top-level Lab (403) *)
      let* _ =
        Test_utils.assert_json_post ~handler:proj_user_app
          ~path:"/api/v1/storage-units"
          ~body:(Printf.sprintf {|{"name": "%s Lab", "unit_type": "Lab"}|} tag)
          ~expected_status:403 "project_user cannot create Lab"
      in

      (* 2. Admin creates Lab -> Freezer -> Shelf -> Rack (Stack 4) -> Box (Grid 9x9) *)
      let* lab_res =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
          ~body:(Printf.sprintf {|{"name": "%s Lab", "unit_type": "Lab"}|} tag)
          ~expected_status:201 "Admin creates Lab"
      in
      let* lab_str = Dream.body lab_res in
      let lab_json = Yojson.Safe.from_string lab_str in
      let lab_id = lab_json |> member "id" |> to_int |> track_unit in
      let lab_short = lab_json |> member "short_id" |> to_string in
      Alcotest.(check bool)
        "Lab short_id starts with LOC-" true
        (String.starts_with ~prefix:"LOC-" lab_short);

      (* project_user CAN create a Freezer under Lab *)
      let* frz_res =
        Test_utils.assert_json_post ~handler:proj_user_app
          ~path:"/api/v1/storage-units"
          ~body:
            (Printf.sprintf
               {|{"name": "%s -80C", "unit_type": "Freezer", "parent_id": %d}|}
               tag lab_id)
          ~expected_status:201 "project_user creates Freezer under Lab"
      in
      let* frz_str = Dream.body frz_res in
      let frz_id =
        Yojson.Safe.from_string frz_str |> member "id" |> to_int |> track_unit
      in

      (* Reject inverted hierarchy: Lab under Freezer *)
      let* _ =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
          ~body:
            (Printf.sprintf
               {|{"name": "Bad Lab", "unit_type": "Lab", "parent_id": %d}|}
               frz_id)
          ~expected_status:400 "Reject Lab nested under Freezer"
      in

      (* Create Rack (Stack of 4) directly under Freezer (skipping Shelf) *)
      let* rack_res =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
          ~body:
            (Printf.sprintf
               {|{"name": "%s Rack A", "unit_type": "Rack", "parent_id": %d, "layout_kind": "Stack", "layout_rows": 4}|}
               tag frz_id)
          ~expected_status:201 "Create 4-slot Stack Rack under Freezer"
      in
      let* rack_str = Dream.body rack_res in
      let rack_id =
        Yojson.Safe.from_string rack_str |> member "id" |> to_int |> track_unit
      in

      (* Create 9x9 Box in Slot 2 of Rack *)
      let* box_res =
        Test_utils.assert_json_post ~handler:proj_user_app
          ~path:"/api/v1/storage-units"
          ~body:
            (Printf.sprintf
               {|{"name": "%s Box 1", "unit_type": "Box", "parent_id": %d, "parent_slot": "Slot 02", "layout_kind": "Grid", "layout_rows": 9, "layout_cols": 9}|}
               tag rack_id)
          ~expected_status:201 "project_user creates 9x9 Box in Rack slot 2"
      in
      let* box_str = Dream.body box_res in
      let box_json = Yojson.Safe.from_string box_str in
      let box_id = box_json |> member "id" |> to_int |> track_unit in
      let box_short = box_json |> member "short_id" |> to_string in
      Alcotest.(check string)
        "Canonicalizes parent_slot 'Slot 02' -> '2'" "2"
        (box_json |> member "parent_slot" |> to_string);

      (* Duplicate child slot in Rack -> 409 Conflict *)
      let* _ =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
          ~body:
            (Printf.sprintf
               {|{"name": "%s Box Dup", "unit_type": "Box", "parent_id": %d, "parent_slot": "2", "layout_kind": "Grid", "layout_rows": 9, "layout_cols": 9}|}
               tag rack_id)
          ~expected_status:409 "Reject duplicate Rack slot for second Box"
      in

      (* Global Lookup resolves LOC-XXXX barcode *)
      let* lookup_res =
        Test_utils.assert_json_get ~handler
          ~path:(Printf.sprintf "/api/v1/lookup?q=%s" box_short)
          ~expected_status:200
          "Global Lookup finds storage unit by LOC short_id"
      in
      let* lookup_body = Dream.body lookup_res in
      let matches =
        Yojson.Safe.from_string lookup_body |> member "matches" |> to_list
      in
      Alcotest.(check int) "Lookup returns 1 match" 1 (List.length matches);
      Alcotest.(check string)
        "Match is storage_unit" "storage_unit"
        (List.hd matches |> member "resource_type" |> to_string);
      Alcotest.(check string)
        "Match URL points to /storage/LOC-..." ("/storage/" ^ box_short)
        (List.hd matches |> member "url" |> to_string);

      (* GET /api/v1/storage-units/:short_id returns full path *)
      let* detail_res =
        Test_utils.assert_json_get ~handler
          ~path:("/api/v1/storage-units/" ^ box_short)
          ~expected_status:200 "GET storage unit detail by short_id"
      in
      let* detail_body = Dream.body detail_res in
      let detail_json = Yojson.Safe.from_string detail_body in
      Alcotest.(check string)
        "Breadcrumb path includes Lab > Freezer > Rack > Box"
        (Printf.sprintf "%s Lab › %s -80C › %s Rack A › %s Box 1" tag tag tag
           tag)
        (detail_json |> member "path_string" |> to_string);

      (* Moving/editing a storage unit with explicit JSON null optional fields succeeds *)
      let* _ =
        Test_utils.assert_json_put ~handler
          ~path:(Printf.sprintf "/api/v1/storage-units/%d" box_id)
          ~body:
            (Printf.sprintf
               {|{"name": "%s Box 1 Moved", "unit_type": "Box", "parent_id": %d, "parent_slot": null, "layout_kind": "Grid", "layout_rows": 9, "layout_cols": 9, "notes": null}|}
               tag frz_id)
          ~expected_status:200
          "PUT storage unit accepts explicit null parent_slot and notes"
      in
      (* Move back to Rack slot 2 for subsequent delete tests *)
      let* _ =
        Test_utils.assert_json_put ~handler
          ~path:(Printf.sprintf "/api/v1/storage-units/%d" box_id)
          ~body:
            (Printf.sprintf
               {|{"name": "%s Box 1", "unit_type": "Box", "parent_id": %d, "parent_slot": "2", "layout_kind": "Grid", "layout_rows": 9, "layout_cols": 9, "notes": null}|}
               tag rack_id)
          ~expected_status:200 "Move Box back to Rack slot 2"
      in

      (* project_user cannot DELETE a storage unit (403) *)
      let* _ =
        Test_utils.assert_json_delete ~handler:proj_user_app
          ~path:(Printf.sprintf "/api/v1/storage-units/%d" box_id)
          ~expected_status:403 "project_user cannot delete storage unit"
      in

      (* Admin cannot delete non-empty Rack (409) *)
      let* _ =
        Test_utils.assert_json_delete ~handler
          ~path:(Printf.sprintf "/api/v1/storage-units/%d" rack_id)
          ~expected_status:409 "Cannot delete Rack while it still has child Box"
      in

      (* Admin deletes leaf Box (204), then Rack (204) *)
      let* _ =
        Test_utils.assert_json_delete ~handler
          ~path:(Printf.sprintf "/api/v1/storage-units/%d" box_id)
          ~expected_status:204 "Admin deletes empty Box"
      in
      let* _ =
        Test_utils.assert_json_delete ~handler
          ~path:(Printf.sprintf "/api/v1/storage-units/%d" rack_id)
          ~expected_status:204 "Admin deletes now-empty Rack"
      in
      Lwt.return ())

let test_placements_conflicts_cryovials_archive_and_scoping _switch () =
  with_storage_cleanup (fun ~track_unit ~track_plate ->
      let open Lwt.Syntax in
      let open Yojson.Safe.Util in
      let tag = unique_tag "StorPlace" in

      (* Setup two projects + strain + samples *)
      let create_project name =
        let* r =
          Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
            ~body:(Printf.sprintf {|{"name": %S, "status": "Active"}|} name)
            ~expected_status:201 ("Create " ^ name)
        in
        let* b = Dream.body r in
        let j = Yojson.Safe.from_string b in
        Lwt.return
          (j |> member "id" |> to_int, j |> member "short_id" |> to_string)
      in
      let* proj_a_id, proj_a_short = create_project (tag ^ " Proj A") in
      let* proj_b_id, _proj_b_short = create_project (tag ^ " Proj B") in

      let* st_res =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/strains"
          ~body:
            (Printf.sprintf
               {|{"genus": "Rhodotorula", "species": "toruloides", "strain_name": "%s_RT1", "domain": "Fungi", "taxonomic_group": "Yeast"}|}
               tag)
          ~expected_status:201 "Create strain"
      in
      let* st_body = Dream.body st_res in
      let strain_id =
        Yojson.Safe.from_string st_body |> member "id" |> to_int
      in

      let create_source_sample proj_id =
        let* r =
          Test_utils.assert_json_post ~handler
            ~path:(Printf.sprintf "/api/v1/projects/%d/samples" proj_id)
            ~body:
              (Printf.sprintf
                 {|{"sample_type": "Liquid Cell Culture", "category": "Source", "strain_id": %d}|}
                 strain_id)
            ~expected_status:201 "Create source sample"
        in
        let* b = Dream.body r in
        let j = Yojson.Safe.from_string b in
        Lwt.return
          (j |> member "id" |> to_int, j |> member "short_id" |> to_string)
      in
      let* sample_a_id, _sample_a_short = create_source_sample proj_a_id in
      let* sample_b_id, _sample_b_short = create_source_sample proj_b_id in

      (* Scoped user assigned ONLY to Project A *)
      let* user_a_email, user_a_app =
        Test_utils.create_scoped_user ~prefix:"stor_proj_a"
          ~role_str:"project_user"
      in
      let* _ =
        Test_utils.assert_json_post ~handler
          ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_a_short)
          ~body:(Printf.sprintf {|{"email": %S}|} user_a_email)
          ~expected_status:204 "Assign user A to Project A"
      in

      (* Create Lab -> Freezer -> Rack (Stack 4) -> Box (Grid 9x9) *)
      let* lab_res =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
          ~body:(Printf.sprintf {|{"name": "%s Lab", "unit_type": "Lab"}|} tag)
          ~expected_status:201 "Create Lab"
      in
      let* lab_str = Dream.body lab_res in
      let lab_id =
        Yojson.Safe.from_string lab_str |> member "id" |> to_int |> track_unit
      in

      let* frz_res =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
          ~body:
            (Printf.sprintf
               {|{"name": "%s Freezer", "unit_type": "Freezer", "parent_id": %d}|}
               tag lab_id)
          ~expected_status:201 "Create Freezer"
      in
      let* frz_str = Dream.body frz_res in
      let frz_id =
        Yojson.Safe.from_string frz_str |> member "id" |> to_int |> track_unit
      in

      let* rack_res =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
          ~body:
            (Printf.sprintf
               {|{"name": "%s Rack", "unit_type": "Rack", "parent_id": %d, "layout_kind": "Stack", "layout_rows": 4}|}
               tag frz_id)
          ~expected_status:201 "Create Stack Rack"
      in
      let* rack_str = Dream.body rack_res in
      let rack_id =
        Yojson.Safe.from_string rack_str |> member "id" |> to_int |> track_unit
      in

      let* box_res =
        Test_utils.assert_json_post ~handler ~path:"/api/v1/storage-units"
          ~body:
            (Printf.sprintf
               {|{"name": "%s Cryobox", "unit_type": "Box", "parent_id": %d, "parent_slot": "1", "layout_kind": "Grid", "layout_rows": 9, "layout_cols": 9}|}
               tag rack_id)
          ~expected_status:201 "Create 9x9 Box in Rack slot 1"
      in
      let* box_str = Dream.body box_res in
      let box_json = Yojson.Safe.from_string box_str in
      let box_id = box_json |> member "id" |> to_int |> track_unit in
      let box_short = box_json |> member "short_id" |> to_string in

      (* 1. Atomic 1-step cryovial creation & storage via scanned LOC short_id *)
      let* cryo_a_res =
        Test_utils.assert_json_post ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/samples/%d/cryovials" sample_a_id)
          ~body:
            (Printf.sprintf
               {|{"name": "%s Cryo A", "storage_unit_identifier": %S, "slot": "b04", "notes": "Master glycerol"}|}
               tag box_short)
          ~expected_status:201 "User A creates and stores 1-well Cryovial in B4"
      in
      let* cryo_a_body = Dream.body cryo_a_res in
      let cryo_a_json = Yojson.Safe.from_string cryo_a_body in
      let cryo_a_plate = cryo_a_json |> member "plate" in
      let cryo_a_id = cryo_a_plate |> member "id" |> to_int |> track_plate in
      Alcotest.(check string)
        "Cryovial has container_type Cryovial" "Cryovial"
        (cryo_a_plate |> member "container_type" |> to_string);
      Alcotest.(check string)
        "Cryovial has 1-well format" "1-well"
        (cryo_a_plate |> member "plate_format" |> to_string);
      Alcotest.(check string)
        "Canonical slot B4 embedded on plate.storage" "B4"
        (cryo_a_plate |> member "storage" |> member "slot" |> to_string);

      (* 2. Attempting 1-step cryovial into occupied slot B4 (via row-major index 13) rolls back cleanly with 409 *)
      let* plates_before_res =
        Test_utils.assert_json_get ~handler
          ~path:(Printf.sprintf "/api/v1/projects/%d/plates" proj_a_id)
          ~expected_status:200 "Count Project A plates before conflict"
      in
      let* plates_before_body = Dream.body plates_before_res in
      let count_before =
        Yojson.Safe.from_string plates_before_body |> member "count" |> to_int
      in
      let* _ =
        Test_utils.assert_json_post ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/samples/%d/cryovials" sample_a_id)
          ~body:
            (Printf.sprintf
               {|{"name": "%s Cryo Rollback", "storage_unit_id": %d, "slot": "13"}|}
               tag box_id)
          ~expected_status:409 "Reject row-major index 13 (B4) conflict"
      in
      let* plates_after_res =
        Test_utils.assert_json_get ~handler
          ~path:(Printf.sprintf "/api/v1/projects/%d/plates" proj_a_id)
          ~expected_status:200 "Count Project A plates after conflict"
      in
      let* plates_after_body = Dream.body plates_after_res in
      let count_after =
        Yojson.Safe.from_string plates_after_body |> member "count" |> to_int
      in
      Alcotest.(check int)
        "Failed 1-step cryovial rolled back with no orphan plate" count_before
        count_after;

      (* 3. Admin creates Project B Cryovial in same shared Box at C5 *)
      let* cryo_b_res =
        Test_utils.assert_json_post ~handler
          ~path:(Printf.sprintf "/api/v1/samples/%d/cryovials" sample_b_id)
          ~body:
            (Printf.sprintf
               {|{"name": "%s Secret Proj B Cryo", "storage_unit_id": %d, "slot": "C5"}|}
               tag box_id)
          ~expected_status:201
          "Admin stores Project B cryovial in shared Box C5"
      in
      let* cryo_b_body = Dream.body cryo_b_res in
      let cryo_b_id =
        Yojson.Safe.from_string cryo_b_body
        |> member "plate" |> member "id" |> to_int |> track_plate
      in

      (* 4. Project A user viewing shared Box sees B4 in full, and C5 as occupied+redacted! *)
      let* shared_box_res =
        Test_utils.assert_json_get ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/storage-units/%s" box_short)
          ~expected_status:200 "User A inspects shared Box"
      in
      let* shared_box_body = Dream.body shared_box_res in
      let placements =
        Yojson.Safe.from_string shared_box_body
        |> member "placements" |> to_list
      in
      Alcotest.(check int)
        "Box reports both occupied slots" 2 (List.length placements);
      let c5 =
        List.find (fun p -> p |> member "slot" |> to_string = "C5") placements
      in
      Alcotest.(check bool)
        "Project B slot is marked occupied" true
        (c5 |> member "occupied" |> to_bool);
      Alcotest.(check bool)
        "Project B slot is redacted for User A" true
        (c5 |> member "redacted" |> to_bool);
      Alcotest.(check bool)
        "Redacted slot omits plate_name" true
        (c5 |> member "plate_name" = `Null);

      (* User A cannot move Project B's cryovial (403) *)
      let* _ =
        Test_utils.assert_json_put ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/plates/%d/storage" cryo_b_id)
          ~body:
            (Printf.sprintf {|{"storage_unit_id": %d, "slot": "D1"}|} box_id)
          ~expected_status:403 "User A cannot move Project B container"
      in

      (* 5. Sample, Strain, Project, and Subtree Inventory lookups *)
      let* samp_stor_res =
        Test_utils.assert_json_get ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/samples/%d/storage" sample_a_id)
          ~expected_status:200 "GET sample storage locations"
      in
      let* samp_stor_body = Dream.body samp_stor_res in
      Alcotest.(check int)
        "Sample A has 1 storage entry" 1
        (Yojson.Safe.from_string samp_stor_body |> member "count" |> to_int);

      (* Strain storage is project-scoped: Admin sees 2, User A sees only 1 *)
      let* strain_admin_res =
        Test_utils.assert_json_get ~handler
          ~path:(Printf.sprintf "/api/v1/strains/%d/storage" strain_id)
          ~expected_status:200 "Admin GET strain storage"
      in
      let* strain_admin_body = Dream.body strain_admin_res in
      Alcotest.(check int)
        "Admin sees both Project A and Project B cryovials for strain" 2
        (Yojson.Safe.from_string strain_admin_body |> member "count" |> to_int);

      let* strain_user_a_res =
        Test_utils.assert_json_get ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/strains/%d/storage" strain_id)
          ~expected_status:200 "User A GET strain storage"
      in
      let* strain_user_a_body = Dream.body strain_user_a_res in
      Alcotest.(check int)
        "User A only sees Project A cryovial for strain" 1
        (Yojson.Safe.from_string strain_user_a_body |> member "count" |> to_int);

      let* proj_samp_stor_res =
        Test_utils.assert_json_get ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/projects/%d/sample-storage" proj_a_id)
          ~expected_status:200 "GET project sample-storage summary"
      in
      let* proj_samp_stor_body = Dream.body proj_samp_stor_res in
      Alcotest.(check int)
        "Project A sample-storage has 1 entry" 1
        (Yojson.Safe.from_string proj_samp_stor_body |> member "count" |> to_int);

      (* Subtree search from Lab level finds Cryo A for User A *)
      let* inv_res =
        Test_utils.assert_json_get ~handler:user_a_app
          ~path:
            (Printf.sprintf
               "/api/v1/storage-locations?unit=%d&container_type=Cryovial&q=%s_RT1"
               lab_id tag)
          ~expected_status:200 "Subtree + strain search on storage-locations"
      in
      let* inv_body = Dream.body inv_res in
      Alcotest.(check int)
        "User A finds 1 matching Cryovial in Lab subtree" 1
        (Yojson.Safe.from_string inv_body |> member "count" |> to_int);

      (* 6. Cross-table slot conflict: cannot place a Plate in Rack slot 1 (already occupied by Box) *)
      let* plate_res =
        Test_utils.assert_json_post ~handler:user_a_app ~path:"/api/v1/plates"
          ~body:
            (Printf.sprintf
               {|{"name": "%s 96-Plate", "project_id": %d, "plate_format": "96-well", "container_type": "Plate"}|}
               tag proj_a_id)
          ~expected_status:201 "Create standard 96-well plate"
      in
      let* plate_body = Dream.body plate_res in
      let plate_id =
        Yojson.Safe.from_string plate_body
        |> member "id" |> to_int |> track_plate
      in

      let* _ =
        Test_utils.assert_json_put ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/plates/%d/storage" plate_id)
          ~body:
            (Printf.sprintf {|{"storage_unit_id": %d, "slot": "1"}|} rack_id)
          ~expected_status:409
          "Reject placing Plate in Rack slot 1 occupied by Box"
      in

      (* Reject placing Plate directly in a Lab folder *)
      let* _ =
        Test_utils.assert_json_put ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/plates/%d/storage" plate_id)
          ~body:(Printf.sprintf {|{"storage_unit_id": %d}|} lab_id)
          ~expected_status:400 "Reject placing Plate directly inside Lab"
      in

      (* 7. Resizing Box so occupied slot C5 is out of bounds returns 409 *)
      let* _ =
        Test_utils.assert_json_put ~handler
          ~path:(Printf.sprintf "/api/v1/storage-units/%d" box_id)
          ~body:
            (Printf.sprintf
               {|{"name": "%s Cryobox", "unit_type": "Box", "parent_id": %d, "parent_slot": "1", "layout_kind": "Grid", "layout_rows": 2, "layout_cols": 2}|}
               tag rack_id)
          ~expected_status:409 "Reject shrinking Box below occupied slots B4/C5"
      in

      (* 8. Archiving Cryo A automatically releases slot B4 so Plate can claim B4 *)
      let* _ =
        Test_utils.assert_json_delete ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/plates/%d" cryo_a_id)
          ~expected_status:204 "Archive Cryo A"
      in
      let* _ =
        Test_utils.assert_json_put ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/plates/%d/storage" plate_id)
          ~body:
            (Printf.sprintf
               {|{"storage_unit_id": %d, "slot": "B4", "notes": null}|} box_id)
          ~expected_status:200
          "Slot B4 is now free after archiving Cryo A (accepts null notes)"
      in

      (* 9. Check-out removes plate from storage *)
      let* _ =
        Test_utils.assert_json_delete ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/plates/%d/storage" plate_id)
          ~expected_status:204 "Remove plate from storage"
      in
      let* after_del_res =
        Test_utils.assert_json_get ~handler:user_a_app
          ~path:(Printf.sprintf "/api/v1/plates/%d/storage" plate_id)
          ~expected_status:200
          "GET storage after removal returns null placement"
      in
      let* after_del_body = Dream.body after_del_res in
      Alcotest.(check bool)
        "Placement is null after removal" true
        (Yojson.Safe.from_string after_del_body |> member "placement" = `Null);
      Lwt.return ())

let suite =
  [
    ( "Physical Storage API",
      [
        Alcotest_lwt.test_case
          "Storage Unit Hierarchy, Permissions, and Global Lookup" `Quick
          test_storage_hierarchy_permissions_and_lookup;
        Alcotest_lwt.test_case
          "Placements, Conflicts, 1-Step Cryovials, Archive Release, and \
           Project Scoping"
          `Quick test_placements_conflicts_cryovials_archive_and_scoping;
      ] );
  ]
