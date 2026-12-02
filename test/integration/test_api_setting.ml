open Lwt.Syntax

let test_get_setting _switch () =
  let req =
    Test_utils.json_get ~path:"/api/v1/settings/project_metadata_template"
  in
  let response = Dream.test Test_utils.admin_app req in
  let status = Dream.status response |> Dream.status_to_int in
  let is_ok_or_not_found = status = 200 || status = 404 in
  Alcotest.(check bool)
    "Should return 200 or 404 for getting a setting" true is_ok_or_not_found;
  Lwt.return ()

let test_put_setting_admin _switch () =
  let body =
    {| { "value": [{"key": "Client", "field_type": "String"}, {"key": "Priority", "field_type": "String"}], "description": "Template keys" } |}
  in
  let req =
    Test_utils.json_put ~path:"/api/v1/settings/project_metadata_template" ~body
  in
  let response = Dream.test Test_utils.admin_app req in
  Alcotest.(check int)
    "Should return 204 for valid PUT as admin" 204
    (Dream.status response |> Dream.status_to_int);
  let get_res =
    Dream.test Test_utils.admin_app
      (Test_utils.json_get ~path:"/api/v1/settings/project_metadata_template")
  in
  Alcotest.(check int)
    "Should return 200 when reading updated setting" 200
    (Dream.status get_res |> Dream.status_to_int);
  let* get_body = Dream.body get_res in
  let items = Yojson.Safe.from_string get_body |> Yojson.Safe.Util.to_list in
  Alcotest.(check int) "Updated template has 2 keys" 2 (List.length items);
  Lwt.return ()

let test_put_setting_unauthorized _switch () =
  let body = {| { "value": [{"key": "Client", "field_type": "String"}] } |} in
  let req =
    Test_utils.json_put ~path:"/api/v1/settings/project_metadata_template" ~body
  in
  let response = Dream.test Test_utils.user_app req in
  Alcotest.(check int)
    "Should return 403 for valid PUT as regular user" 403
    (Dream.status response |> Dream.status_to_int);
  Lwt.return ()

let test_bulk_drop_project_metadata_key _switch () =
  let open Yojson.Safe.Util in
  let handler = Test_utils.admin_app in
  let tag =
    Printf.sprintf "DropKey_%d_%d"
      (int_of_float (Unix.gettimeofday () *. 1000.0))
      (Random.int 1000000)
  in
  let keep_key = tag ^ "_Keep" in
  let drop_key = tag ^ "_Legacy" in

  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:"/api/v1/settings/project_metadata_template"
      ~body:
        (Printf.sprintf
           {|{"value": [{"key": %S, "field_type": ["String"]}, {"key": %S, "field_type": ["String"]}]}|}
           keep_key drop_key)
      ~expected_status:204 "Set template with keep and drop keys"
  in
  let create_proj name meta_json =
    let* res =
      Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
        ~body:
          (Printf.sprintf {|{"name": %S, "status": "Active", "metadata": %s}|}
             name meta_json)
        ~expected_status:201 ("Create " ^ name)
    in
    let* b = Dream.body res in
    Lwt.return (Yojson.Safe.from_string b |> member "id" |> to_int)
  in
  let* p1 =
    create_proj (tag ^ " P1")
      (Printf.sprintf {|{%S: "KeepVal", %S: "OldVal1"}|} keep_key drop_key)
  in
  let* p2 =
    create_proj (tag ^ " P2") (Printf.sprintf {|{%S: "OldVal2"}|} drop_key)
  in

  (* 1. Usage endpoint reports exact affected_count = 2 *)
  let* usage_res =
    Test_utils.assert_json_get ~handler
      ~path:"/api/v1/admin/metadata-keys/usage?scope=project"
      ~expected_status:200 "GET project metadata key usage"
  in
  let* usage_body = Dream.body usage_res in
  let usage_keys =
    Yojson.Safe.from_string usage_body |> member "keys" |> to_list
  in
  let find_count k =
    List.find_opt (fun item -> item |> member "key" |> to_string = k) usage_keys
    |> Option.map (fun item -> item |> member "affected_count" |> to_int)
  in
  Alcotest.(check (option int))
    "Usage reports 2 projects with drop_key" (Some 2) (find_count drop_key);
  Alcotest.(check (option int))
    "Usage reports 1 project with keep_key" (Some 1) (find_count keep_key);

  (* 2. Non-admin cannot view usage or drop (403) *)
  let* _ =
    Test_utils.assert_json_get ~handler:Test_utils.user_app
      ~path:"/api/v1/admin/metadata-keys/usage?scope=project"
      ~expected_status:403 "Regular user cannot inspect metadata usage"
  in
  let* _ =
    Test_utils.assert_json_post ~handler:Test_utils.user_app
      ~path:"/api/v1/admin/metadata-keys/drop"
      ~body:
        (Printf.sprintf {|{"scope": "project", "key": %S, "confirm_key": %S}|}
           drop_key drop_key)
      ~expected_status:403 "Regular user cannot drop metadata key"
  in

  (* 3. Mismatched confirm_key returns 400 and leaves data untouched *)
  let* _ =
    Test_utils.assert_json_post ~handler
      ~path:"/api/v1/admin/metadata-keys/drop"
      ~body:
        (Printf.sprintf
           {|{"scope": "project", "key": %S, "confirm_key": "wrong-key"}|}
           drop_key)
      ~expected_status:400 "Mismatched confirm_key is rejected"
  in

  (* 4. Confirmed bulk drop removes key from both projects AND template *)
  let* drop_res =
    Test_utils.assert_json_post ~handler
      ~path:"/api/v1/admin/metadata-keys/drop"
      ~body:
        (Printf.sprintf {|{"scope": "project", "key": %S, "confirm_key": %S}|}
           drop_key drop_key)
      ~expected_status:200 "Confirmed bulk drop succeeds"
  in
  let* drop_body = Dream.body drop_res in
  Alcotest.(check int)
    "Drop reports updated_count = 2" 2
    (Yojson.Safe.from_string drop_body |> member "updated_count" |> to_int);

  (* Project 1 keeps keep_key and loses drop_key *)
  let* p1_res =
    Test_utils.assert_json_get ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%d" p1)
      ~expected_status:200 "GET P1 after drop"
  in
  let* p1_body = Dream.body p1_res in
  let p1_meta = Yojson.Safe.from_string p1_body |> member "metadata" in
  Alcotest.(check string)
    "P1 retains keep_key" "KeepVal"
    (p1_meta |> member keep_key |> to_string);
  Alcotest.(check bool)
    "P1 no longer has drop_key" true
    (p1_meta |> member drop_key = `Null);

  (* Project 2 had ONLY drop_key -> metadata becomes null (no empty {}) *)
  let* p2_res =
    Test_utils.assert_json_get ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%d" p2)
      ~expected_status:200 "GET P2 after drop"
  in
  let* p2_body = Dream.body p2_res in
  Alcotest.(check bool)
    "P2 metadata collapsed to null" true
    (Yojson.Safe.from_string p2_body |> member "metadata" = `Null);

  (* Template also removed drop_key *)
  let* tmpl_res =
    Test_utils.assert_json_get ~handler
      ~path:"/api/v1/settings/project_metadata_template" ~expected_status:200
      "GET project_metadata_template after drop"
  in
  let* tmpl_body = Dream.body tmpl_res in
  let tmpl_keys =
    Yojson.Safe.from_string tmpl_body
    |> to_list
    |> List.map (fun d -> d |> member "key" |> to_string)
  in
  Alcotest.(check (list string))
    "Template only retains keep_key" [ keep_key ] tmpl_keys;
  Lwt.return ()

let test_bulk_drop_community_metadata_and_invalid_scope _switch () =
  let open Yojson.Safe.Util in
  let handler = Test_utils.admin_app in
  let tag =
    Printf.sprintf "DropComm_%d_%d"
      (int_of_float (Unix.gettimeofday () *. 1000.0))
      (Random.int 1000000)
  in
  let drop_key = tag ^ "_Env" in
  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:"/api/v1/settings/community_metadata_template"
      ~body:
        (Printf.sprintf {|{"value": [{"key": %S, "field_type": ["String"]}]}|}
           drop_key)
      ~expected_status:204 "Set community template"
  in
  let* comm_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/communities"
      ~body:
        (Printf.sprintf {|{"name": %S, "metadata": {%S: "Soil"}}|}
           (tag ^ " Comm") drop_key)
      ~expected_status:201 "Create community with metadata"
  in
  let* comm_body = Dream.body comm_res in
  let comm_id = Yojson.Safe.from_string comm_body |> member "id" |> to_int in

  (* Invalid scope returns 400 *)
  let* _ =
    Test_utils.assert_json_get ~handler
      ~path:"/api/v1/admin/metadata-keys/usage?scope=invalid"
      ~expected_status:400 "Invalid usage scope returns 400"
  in
  let* _ =
    Test_utils.assert_json_post ~handler
      ~path:"/api/v1/admin/metadata-keys/drop"
      ~body:
        (Printf.sprintf {|{"scope": "invalid", "key": %S, "confirm_key": %S}|}
           drop_key drop_key)
      ~expected_status:400 "Invalid drop scope returns 400"
  in

  (* Drop community key *)
  let* drop_res =
    Test_utils.assert_json_post ~handler
      ~path:"/api/v1/admin/metadata-keys/drop"
      ~body:
        (Printf.sprintf {|{"scope": "community", "key": %S, "confirm_key": %S}|}
           drop_key drop_key)
      ~expected_status:200 "Drop community metadata key"
  in
  let* drop_body = Dream.body drop_res in
  Alcotest.(check int)
    "Community drop updated_count = 1" 1
    (Yojson.Safe.from_string drop_body |> member "updated_count" |> to_int);

  let* after_res =
    Test_utils.assert_json_get ~handler
      ~path:(Printf.sprintf "/api/v1/communities/%d" comm_id)
      ~expected_status:200 "GET community after drop"
  in
  let* after_body = Dream.body after_res in
  Alcotest.(check bool)
    "Community metadata is null after dropping sole key" true
    (Yojson.Safe.from_string after_body
    |> member "community" |> member "metadata" = `Null);
  Lwt.return ()

let suite =
  [
    ( "Setting API",
      [
        Alcotest_lwt.test_case "GET setting" `Quick test_get_setting;
        Alcotest_lwt.test_case "PUT setting admin" `Quick test_put_setting_admin;
        Alcotest_lwt.test_case "PUT setting unauthorized" `Quick
          test_put_setting_unauthorized;
        Alcotest_lwt.test_case
          "Bulk drop project metadata key requires confirmation and cleans data"
          `Quick test_bulk_drop_project_metadata_key;
        Alcotest_lwt.test_case
          "Bulk drop community metadata key and reject invalid scope" `Quick
          test_bulk_drop_community_metadata_and_invalid_scope;
      ] );
  ]
