(* Test Definitions for API endpoint /api/projects *)

let handler = Test_utils.admin_app

open Lwt.Syntax

let test_create_malformed_json _switch () =
  let body = {| {"name": "Broken JSON", |} in
  let req = Test_utils.json_post ~path:"/api/v1/projects" ~body in
  let response = Dream.test handler req in
  Alcotest.(check int)
    "Should return 400 for bad JSON" 400
    (Dream.status response |> Dream.status_to_int);
  Lwt.return ()

let test_create_missing_name _switch () =
  let body = {| {"description": "This is a test project"} |} in
  let req = Test_utils.json_post ~path:"/api/v1/projects" ~body in
  let response = Dream.test handler req in
  Alcotest.(check int)
    "Should return 400 for missing name" 400
    (Dream.status response |> Dream.status_to_int);
  Lwt.return ()

let test_create_with_metadata _switch () =
  let template_body =
    {| { "value": [{"key": "Client", "field_type": ["String"]}] } |}
  in
  let template_req =
    Test_utils.json_put ~path:"/api/v1/settings/project_metadata_template"
      ~body:template_body
  in
  let _ = Dream.test Test_utils.admin_app template_req in

  let body =
    {| {
    "name": "Project with metadata",
    "status": "Pending",
    "metadata": { "Client": "Acme Corp" }
  } |}
  in
  let req = Test_utils.json_post ~path:"/api/v1/projects" ~body in
  let response = Dream.test Test_utils.admin_app req in
  Alcotest.(check int)
    "Should return 201 for valid creation with metadata" 201
    (Dream.status response |> Dream.status_to_int);

  let* body_str = Dream.body response in
  let json = Yojson.Safe.from_string body_str in

  let metadata_json = Yojson.Safe.Util.member "metadata" json in
  let client =
    metadata_json
    |> Yojson.Safe.Util.member "Client"
    |> Yojson.Safe.Util.to_string
  in
  Alcotest.(check string) "Should retain client metadata" "Acme Corp" client;
  Lwt.return ()

let test_create_without_metadata _switch () =
  let body =
    {| { "name": "Project without metadata", "status": "Pending" } |}
  in
  let req = Test_utils.json_post ~path:"/api/v1/projects" ~body in
  let response = Dream.test Test_utils.admin_app req in
  let* body_str = Dream.body response in
  Alcotest.(check int)
    ("Should return 201 for valid creation without metadata, got: " ^ body_str)
    201
    (Dream.status response |> Dream.status_to_int);
  Lwt.return ()

let test_update_project_handles_string_template_and_existing_metadata _switch ()
    =
  (* 1. Set template using bare "String" field_type (as written by settings API / legacy configs) *)
  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:"/api/v1/settings/project_metadata_template"
      ~body:
        {|{"value": [{"key": "Client", "field_type": "String"}], "description": "Default keys"}|}
      ~expected_status:204 "Set template with bare String field_type"
  in
  let* create_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
      ~body:
        {|{"name": "Template Compat Project", "status": "Active", "metadata": {"Client": "ExFAB"}}|}
      ~expected_status:201 "Create project with bare-String template"
  in
  let* create_str = Dream.body create_res in
  let short_id =
    Yojson.Safe.from_string create_str
    |> Yojson.Safe.Util.member "short_id"
    |> Yojson.Safe.Util.to_string
  in

  (* 2. Clear template to [] (simulating template change or imported project like UCR-029),
     then Archive and Restore via PUT while preserving the project's existing metadata keys *)
  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:"/api/v1/settings/project_metadata_template"
      ~body:{|{"value": [], "description": "Default metadata keys"}|}
      ~expected_status:204 "Clear project_metadata_template"
  in
  let* upd_res =
    Test_utils.assert_json_put ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%s" short_id)
      ~body:
        {|{"name": "Template Compat Project", "status": "Archived", "metadata": {"Client": "ExFAB"}}|}
      ~expected_status:200
      "Archive project via PUT preserves existing metadata keys"
  in
  let* upd_str = Dream.body upd_res in
  let status_after =
    Yojson.Safe.from_string upd_str
    |> Yojson.Safe.Util.member "status"
    |> Yojson.Safe.Util.to_string
  in
  Alcotest.(check string) "Status updated to Archived" "Archived" status_after;
  Lwt.return ()

let test_update_project_preserves_retired_enum_option _switch () =
  (* 1. Create project with Enum option "Pilot" *)
  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:"/api/v1/settings/project_metadata_template"
      ~body:
        {|{"value": [{"key": "Application", "field_type": ["Enum", ["Phenotyping", "Pilot"]]}]}|}
      ~expected_status:204 "Set Enum metadata template with Pilot"
  in
  let* create_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
      ~body:
        {|{"name": "Enum Legacy Project", "status": "Active", "metadata": {"Application": "Pilot"}}|}
      ~expected_status:201 "Create project with Pilot"
  in
  let* create_str = Dream.body create_res in
  let short_id =
    Yojson.Safe.from_string create_str
    |> Yojson.Safe.Util.member "short_id"
    |> Yojson.Safe.Util.to_string
  in

  (* 2. Edit template to retire "Pilot" and add "NGS Library Prep" *)
  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:"/api/v1/settings/project_metadata_template"
      ~body:
        {|{"value": [{"key": "Application", "field_type": ["Enum", ["Phenotyping", "NGS Library Prep"]]}]}|}
      ~expected_status:204 "Edit Enum template to remove Pilot"
  in

  (* 3. Updating the existing project while keeping retired "Pilot" succeeds *)
  let* upd_res =
    Test_utils.assert_json_put ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%s" short_id)
      ~body:
        {|{"name": "Enum Legacy Project", "description": "Updated", "status": "Active", "metadata": {"Application": "Pilot"}}|}
      ~expected_status:200
      "PUT existing project preserves retired Enum option Pilot"
  in
  let* upd_str = Dream.body upd_res in
  let app_after =
    Yojson.Safe.from_string upd_str
    |> Yojson.Safe.Util.member "metadata"
    |> Yojson.Safe.Util.member "Application"
    |> Yojson.Safe.Util.to_string
  in
  Alcotest.(check string) "Legacy Enum option preserved" "Pilot" app_after;

  (* 4. Arbitrary unknown Enum option is still rejected on PUT (400) *)
  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%s" short_id)
      ~body:
        {|{"name": "Enum Legacy Project", "status": "Active", "metadata": {"Application": "NotAnOption"}}|}
      ~expected_status:400 "PUT rejects unknown Enum option"
  in

  (* 5. Creating a NEW project with retired "Pilot" is rejected (400) *)
  let* _ =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
      ~body:
        {|{"name": "New Pilot Project", "status": "Active", "metadata": {"Application": "Pilot"}}|}
      ~expected_status:400 "POST new project rejects retired Enum option"
  in
  Lwt.return ()

let test_project_team_management_rbac _switch () =
  let open Yojson.Safe.Util in
  let create_project name =
    let* res =
      Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
        ~body:(Printf.sprintf {|{"name": %S, "status": "Active"}|} name)
        ~expected_status:201 ("Create project " ^ name)
    in
    let* s = Dream.body res in
    Lwt.return (Yojson.Safe.from_string s |> member "short_id" |> to_string)
  in
  let* proj_a = create_project "Team RBAC Project A" in
  let* proj_b = create_project "Team RBAC Project B" in

  let* _lm_email, lab_mgr_app =
    Test_utils.create_scoped_user ~prefix:"team_lm" ~role_str:"lab_manager"
  in
  let* pm_email, proj_mgr_app =
    Test_utils.create_scoped_user ~prefix:"team_pm" ~role_str:"project_manager"
  in
  let* pu_email, proj_user_app =
    Test_utils.create_scoped_user ~prefix:"team_pu" ~role_str:"project_user"
  in
  let* target_email, _target_app =
    Test_utils.create_scoped_user ~prefix:"team_member" ~role_str:"project_user"
  in

  (* Admin assigns project_manager and project_user to proj_a only *)
  let* _ =
    Test_utils.assert_json_post ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_a)
      ~body:(Printf.sprintf {|{"email": %S}|} pm_email)
      ~expected_status:204 "Admin assigns PM to proj_a"
  in
  let* _ =
    Test_utils.assert_json_post ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_a)
      ~body:(Printf.sprintf {|{"email": %S}|} pu_email)
      ~expected_status:204 "Admin assigns PU to proj_a"
  in

  (* Lab_manager can add & remove team members on any project *)
  let* _ =
    Test_utils.assert_json_post ~handler:lab_mgr_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_b)
      ~body:(Printf.sprintf {|{"email": %S}|} target_email)
      ~expected_status:204 "Lab_manager can add user to any project"
  in
  let* _ =
    Test_utils.assert_json_delete ~handler:lab_mgr_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users/%s" proj_b target_email)
      ~expected_status:204 "Lab_manager can remove user from any project"
  in

  (* Assigned Project_manager can add & remove team members on proj_a *)
  let* _ =
    Test_utils.assert_json_post ~handler:proj_mgr_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_a)
      ~body:(Printf.sprintf {|{"email": %S}|} target_email)
      ~expected_status:204 "Assigned PM can add user to proj_a"
  in
  let* team_res =
    Test_utils.assert_json_get ~handler:proj_mgr_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_a)
      ~expected_status:200 "Assigned PM can list proj_a team"
  in
  let* team_body = Dream.body team_res in
  let team_emails =
    Yojson.Safe.from_string team_body
    |> member "data" |> to_list
    |> List.map (fun u -> u |> member "email" |> to_string)
  in
  Alcotest.(check bool)
    "Target user is in proj_a team" true
    (List.mem target_email team_emails);
  let* _ =
    Test_utils.assert_json_delete ~handler:proj_mgr_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users/%s" proj_a target_email)
      ~expected_status:204 "Assigned PM can remove user from proj_a"
  in

  (* Unassigned Project_manager is forbidden from modifying proj_b team *)
  let* _ =
    Test_utils.assert_json_post ~handler:proj_mgr_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_b)
      ~body:(Printf.sprintf {|{"email": %S}|} target_email)
      ~expected_status:403 "Unassigned PM cannot add user to proj_b"
  in
  let* _ =
    Test_utils.assert_json_delete ~handler:proj_mgr_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users/%s" proj_b pm_email)
      ~expected_status:403 "Unassigned PM cannot remove user from proj_b"
  in

  (* Assigned Project_user is forbidden from adding or removing team members *)
  let* _ =
    Test_utils.assert_json_post ~handler:proj_user_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_a)
      ~body:(Printf.sprintf {|{"email": %S}|} target_email)
      ~expected_status:403 "Assigned project_user cannot add user to proj_a"
  in
  let* _ =
    Test_utils.assert_json_delete ~handler:proj_user_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users/%s" proj_a pm_email)
      ~expected_status:403
      "Assigned project_user cannot remove user from proj_a"
  in
  Lwt.return ()

let suite =
  [
    ( "Project API",
      [
        Alcotest_lwt.test_case "Reject Malformed JSON" `Quick
          test_create_malformed_json;
        Alcotest_lwt.test_case "Reject Missing Name" `Quick
          test_create_missing_name;
        Alcotest_lwt.test_case "Create with metadata" `Quick
          test_create_with_metadata;
        Alcotest_lwt.test_case "Create without metadata" `Quick
          test_create_without_metadata;
        Alcotest_lwt.test_case
          "Update project with String template and existing metadata" `Quick
          test_update_project_handles_string_template_and_existing_metadata;
        Alcotest_lwt.test_case
          "Update project preserves retired Enum metadata option" `Quick
          test_update_project_preserves_retired_enum_option;
        Alcotest_lwt.test_case "Project Team Management RBAC" `Quick
          test_project_team_management_rbac;
      ] );
  ]
