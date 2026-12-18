(* Integration Tests for Personal Access Tokens (/api/v1/tokens & Bearer auth) *)

open Lwt.Syntax
open Yojson.Safe.Util

let gen_random_token () =
  let raw_32 =
    let ic = open_in_bin "/dev/urandom" in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () -> really_input_string ic 32)
  in
  Result.get_ok (Exlab_core.Api_token.generate ~random_bytes:raw_32)

let bearer_request ~method_ ~path ?body token =
  let headers =
    ("Authorization", "Bearer " ^ token)
    ::
    (match body with
    | Some _ -> [ ("Content-Type", "application/json") ]
    | None -> [])
  in
  let req = Dream.request ~method_ ~headers ~target:path "" in
  (match body with Some b -> Dream.set_body req b | None -> ());
  req

let mint_token ~app ~name ?scopes ?expires_in_days () =
  let fields =
    [ ("name", `String name) ]
    @ (match scopes with
      | Some scs -> [ ("scopes", `List (List.map (fun s -> `String s) scs)) ]
      | None -> [])
    @
    match expires_in_days with
    | Some d -> [ ("expires_in_days", `Int d) ]
    | None -> []
  in
  let body = Yojson.Safe.to_string (`Assoc fields) in
  let* res =
    Test_utils.assert_json_post ~handler:app ~path:"/api/v1/tokens" ~body
      ~expected_status:201 ("Mint PAT " ^ name)
  in
  let* body_str = Dream.body res in
  Lwt.return (body_str, Yojson.Safe.from_string body_str)

let test_mint_and_authenticate_me _switch () =
  let* email, user_session_app =
    Test_utils.create_scoped_user ~prefix:"pat_me" ~role_str:"lab_manager"
  in
  let* raw_body, created_json =
    mint_token ~app:user_session_app ~name:"Claude MCP Laptop" ()
  in
  Alcotest.(check bool)
    "Response omits token_hash" false
    (Re.execp (Re.compile (Re.str "token_hash")) raw_body);
  let plaintext = created_json |> member "plaintext_token" |> to_string in
  let token_prefix = created_json |> member "token_prefix" |> to_string in
  let scopes =
    created_json |> member "scopes" |> to_list |> List.map to_string
  in
  Alcotest.(check bool)
    "Plaintext starts with exlab_pat_" true
    (String.starts_with ~prefix:"exlab_pat_" plaintext);
  Alcotest.(check bool)
    "Plaintext starts with token_prefix" true
    (String.starts_with ~prefix:token_prefix plaintext);
  Alcotest.(check (list string)) "Default scope is [read]" [ "read" ] scopes;

  (* Authenticate against unauthenticated Test_utils.app using Bearer header only *)
  let req = bearer_request ~method_:`GET ~path:"/api/v1/me" plaintext in
  let res = Dream.test Test_utils.app req in
  Alcotest.(check int)
    "GET /api/v1/me with PAT returns 200" 200
    (Dream.status res |> Dream.status_to_int);
  let* me_body = Dream.body res in
  let me_json = Yojson.Safe.from_string me_body in
  Alcotest.(check string)
    "Authenticated email matches token owner" email
    (me_json |> member "email" |> to_string);
  Alcotest.(check string)
    "Authenticated role matches token owner" "lab_manager"
    (me_json |> member "role" |> to_string);
  Lwt.return ()

let test_pat_enforces_role_and_project_rbac _switch () =
  let create_project name =
    let* res =
      Test_utils.assert_json_post ~handler:Test_utils.admin_app
        ~path:"/api/v1/projects"
        ~body:(Printf.sprintf {|{"name": %S, "status": "Active"}|} name)
        ~expected_status:201 ("Create project " ^ name)
    in
    let* s = Dream.body res in
    Lwt.return (Yojson.Safe.from_string s |> member "short_id" |> to_string)
  in
  let* proj_a = create_project "PAT Scope Project A" in
  let* proj_b = create_project "PAT Scope Project B" in

  let* pu_email, pu_session_app =
    Test_utils.create_scoped_user ~prefix:"pat_pu" ~role_str:"project_user"
  in
  let* _adm_email, adm_session_app =
    Test_utils.create_scoped_user ~prefix:"pat_adm" ~role_str:"admin"
  in
  (* Assign project_user to proj_a only *)
  let* _ =
    Test_utils.assert_json_post ~handler:Test_utils.admin_app
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_a)
      ~body:(Printf.sprintf {|{"email": %S}|} pu_email)
      ~expected_status:204 "Assign project_user to proj_a"
  in

  let* _, pu_tok_json = mint_token ~app:pu_session_app ~name:"PU MCP" () in
  let pu_tok = pu_tok_json |> member "plaintext_token" |> to_string in
  let* _, adm_tok_json = mint_token ~app:adm_session_app ~name:"Admin MCP" () in
  let adm_tok = adm_tok_json |> member "plaintext_token" |> to_string in

  (* project_user PAT sees only proj_a in GET /api/v1/projects *)
  let res_list =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET ~path:"/api/v1/projects" pu_tok)
  in
  Alcotest.(check int)
    "PU PAT GET /api/v1/projects returns 200" 200
    (Dream.status res_list |> Dream.status_to_int);
  let* list_body = Dream.body res_list in
  let visible_ids =
    Yojson.Safe.from_string list_body
    |> member "data" |> to_list
    |> List.map (fun p -> p |> member "short_id" |> to_string)
  in
  Alcotest.(check bool) "PU PAT sees proj_a" true (List.mem proj_a visible_ids);
  Alcotest.(check bool)
    "PU PAT does not see proj_b" false
    (List.mem proj_b visible_ids);

  (* project_user PAT gets 200 on proj_a and 403 on proj_b *)
  let res_a =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET
         ~path:(Printf.sprintf "/api/v1/projects/%s" proj_a)
         pu_tok)
  in
  Alcotest.(check int)
    "PU PAT GET authorized project returns 200" 200
    (Dream.status res_a |> Dream.status_to_int);
  let res_b =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET
         ~path:(Printf.sprintf "/api/v1/projects/%s" proj_b)
         pu_tok)
  in
  Alcotest.(check int)
    "PU PAT GET unauthorized project returns 403" 403
    (Dream.status res_b |> Dream.status_to_int);

  (* Auth.role_required respects PAT role *)
  let res_pu_users =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET ~path:"/api/v1/users" pu_tok)
  in
  Alcotest.(check int)
    "PU PAT GET /api/v1/users returns 403" 403
    (Dream.status res_pu_users |> Dream.status_to_int);
  let res_adm_users =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET ~path:"/api/v1/users" adm_tok)
  in
  Alcotest.(check int)
    "Admin PAT GET /api/v1/users returns 200" 200
    (Dream.status res_adm_users |> Dream.status_to_int);
  Lwt.return ()

let test_scope_enforcement_and_session_only_guards _switch () =
  let* _email, adm_session_app =
    Test_utils.create_scoped_user ~prefix:"pat_scope" ~role_str:"admin"
  in
  let* _, ro_json =
    mint_token ~app:adm_session_app ~name:"ReadOnly MCP" ~scopes:[ "read" ] ()
  in
  let ro_tok = ro_json |> member "plaintext_token" |> to_string in
  let* _, rw_json =
    mint_token ~app:adm_session_app ~name:"ReadWrite Bot"
      ~scopes:[ "read_write" ] ()
  in
  let rw_tok = rw_json |> member "plaintext_token" |> to_string in

  (* read-only PAT blocked on POST /api/v1/projects, POST /api/v1/tokens, PUT /api/v1/me/password *)
  let proj_body = {|{"name": "PAT Write Attempt", "status": "Active"}|} in
  let res_ro_proj =
    Dream.test Test_utils.app
      (bearer_request ~method_:`POST ~path:"/api/v1/projects" ~body:proj_body
         ro_tok)
  in
  Alcotest.(check int)
    "Read-only PAT gets 403 on POST /api/v1/projects" 403
    (Dream.status res_ro_proj |> Dream.status_to_int);

  let tok_body = {|{"name": "Nested Token"}|} in
  let res_ro_tok =
    Dream.test Test_utils.app
      (bearer_request ~method_:`POST ~path:"/api/v1/tokens" ~body:tok_body
         ro_tok)
  in
  Alcotest.(check int)
    "Read-only PAT gets 403 on POST /api/v1/tokens" 403
    (Dream.status res_ro_tok |> Dream.status_to_int);

  let pw_body =
    {|{"current_password": "password123", "new_password": "newpassword456"}|}
  in
  let res_ro_pw =
    Dream.test Test_utils.app
      (bearer_request ~method_:`PUT ~path:"/api/v1/me/password" ~body:pw_body
         ro_tok)
  in
  Alcotest.(check int)
    "Read-only PAT gets 403 on PUT /api/v1/me/password" 403
    (Dream.status res_ro_pw |> Dream.status_to_int);

  (* read_write PAT succeeds on POST /api/v1/projects, but STILL gets 403 on POST /api/v1/tokens and PUT /api/v1/me/password *)
  let res_rw_proj =
    Dream.test Test_utils.app
      (bearer_request ~method_:`POST ~path:"/api/v1/projects" ~body:proj_body
         rw_tok)
  in
  Alcotest.(check int)
    "Read-write PAT succeeds on POST /api/v1/projects" 201
    (Dream.status res_rw_proj |> Dream.status_to_int);

  let res_rw_tok =
    Dream.test Test_utils.app
      (bearer_request ~method_:`POST ~path:"/api/v1/tokens" ~body:tok_body
         rw_tok)
  in
  Alcotest.(check int)
    "Read-write PAT gets 403 on POST /api/v1/tokens (session-only)" 403
    (Dream.status res_rw_tok |> Dream.status_to_int);

  let res_rw_pw =
    Dream.test Test_utils.app
      (bearer_request ~method_:`PUT ~path:"/api/v1/me/password" ~body:pw_body
         rw_tok)
  in
  Alcotest.(check int)
    "Read-write PAT gets 403 on PUT /api/v1/me/password (session-only)" 403
    (Dream.status res_rw_pw |> Dream.status_to_int);
  Lwt.return ()

let test_list_revoke_expiry_and_fail_closed _switch () =
  let* _alice_email, alice_app =
    Test_utils.create_scoped_user ~prefix:"pat_alice" ~role_str:"project_user"
  in
  let* _bob_email, bob_app =
    Test_utils.create_scoped_user ~prefix:"pat_bob" ~role_str:"project_user"
  in
  let* _, alice_tok1_json = mint_token ~app:alice_app ~name:"Alice MCP 1" () in
  let alice_uid1 = alice_tok1_json |> member "uid" |> to_string in
  let alice_pt1 = alice_tok1_json |> member "plaintext_token" |> to_string in

  let* _, alice_tok2_json = mint_token ~app:alice_app ~name:"Alice MCP 2" () in
  let alice_uid2 = alice_tok2_json |> member "uid" |> to_string in
  let alice_pt2 = alice_tok2_json |> member "plaintext_token" |> to_string in

  let* _, bob_tok_json = mint_token ~app:bob_app ~name:"Bob MCP" () in
  let bob_uid = bob_tok_json |> member "uid" |> to_string in

  (* Use Alice's first token so last_used_at is recorded *)
  let use_res =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET ~path:"/api/v1/me" alice_pt1)
  in
  Alcotest.(check int)
    "Alice PAT1 authenticates" 200
    (Dream.status use_res |> Dream.status_to_int);

  (* GET /api/v1/tokens lists only Alice's tokens, never hash or plaintext *)
  let* list_res =
    Test_utils.assert_json_get ~handler:alice_app ~path:"/api/v1/tokens"
      ~expected_status:200 "Alice lists her tokens"
  in
  let* list_body = Dream.body list_res in
  Alcotest.(check bool)
    "List omits token_hash" false
    (Re.execp (Re.compile (Re.str "token_hash")) list_body);
  Alcotest.(check bool)
    "List omits plaintext_token" false
    (Re.execp (Re.compile (Re.str "plaintext_token")) list_body);
  Alcotest.(check bool)
    "List omits raw secret" false
    (Re.execp (Re.compile (Re.str alice_pt1)) list_body);
  let list_json = Yojson.Safe.from_string list_body in
  let tokens = list_json |> member "data" |> to_list in
  Alcotest.(check int) "Alice sees exactly 2 tokens" 2 (List.length tokens);
  let uids = List.map (fun t -> t |> member "uid" |> to_string) tokens in
  Alcotest.(check bool)
    "Alice does not see Bob's token" false (List.mem bob_uid uids);
  let tok1_entry =
    List.find (fun t -> t |> member "uid" |> to_string = alice_uid1) tokens
  in
  Alcotest.(check bool)
    "Used token has last_used_at set" true
    (tok1_entry |> member "last_used_at" <> `Null);

  (* Read-only PAT cannot revoke tokens *)
  let res_ro_del =
    Dream.test Test_utils.app
      (bearer_request ~method_:`DELETE
         ~path:("/api/v1/tokens/" ^ alice_uid1)
         alice_pt1)
  in
  Alcotest.(check int)
    "Read-only PAT gets 403 on DELETE /api/v1/tokens/:uid" 403
    (Dream.status res_ro_del |> Dream.status_to_int);

  (* Bob cannot revoke Alice's token *)
  let* _ =
    Test_utils.assert_json_delete ~handler:bob_app
      ~path:("/api/v1/tokens/" ^ alice_uid1)
      ~expected_status:403 "Bob cannot revoke Alice's token"
  in

  (* Alice revokes her own token 1 -> 204, then token 1 returns 401 *)
  let* _ =
    Test_utils.assert_json_delete ~handler:alice_app
      ~path:("/api/v1/tokens/" ^ alice_uid1)
      ~expected_status:204 "Alice revokes her own token"
  in
  let res_revoked =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET ~path:"/api/v1/me" alice_pt1)
  in
  Alcotest.(check int)
    "Revoked PAT returns 401" 401
    (Dream.status res_revoked |> Dream.status_to_int);

  (* Admin can revoke Alice's token 2 -> 204, then token 2 returns 401 *)
  let* _ =
    Test_utils.assert_json_delete ~handler:Test_utils.admin_app
      ~path:("/api/v1/tokens/" ^ alice_uid2)
      ~expected_status:204 "Admin revokes Alice's second token"
  in
  let res_admin_revoked =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET ~path:"/api/v1/me" alice_pt2)
  in
  Alcotest.(check int)
    "Admin-revoked PAT returns 401" 401
    (Dream.status res_admin_revoked |> Dream.status_to_int);

  (* Expired token returns 401 *)
  let alice_user_id = alice_tok1_json |> member "user_id" |> to_int in
  let now = Unix.time () in
  let expired_pt, expired_prefix, expired_hash = gen_random_token () in
  let exp_created =
    Lwt_main.run
      (Exlab_storage.Api_token.create ~user_id:alice_user_id ~name:"Expired PAT"
         ~token_prefix:expired_prefix ~token_hash:expired_hash
         ~scopes:[ Exlab_core.Api_token.Read ]
         ~expires_at:(Some (now -. 1.0))
         ~now:(now -. 100.0))
  in
  (match exp_created with
  | Ok _ -> ()
  | Error e ->
      Alcotest.fail
        ("Failed inserting expired test token: " ^ Caqti_error.show e));
  let res_expired =
    Dream.test Test_utils.app
      (bearer_request ~method_:`GET ~path:"/api/v1/me" expired_pt)
  in
  Alcotest.(check int)
    "Expired PAT returns 401" 401
    (Dream.status res_expired |> Dream.status_to_int);

  (* Invalid Bearer header fails closed (401) even when a valid session exists *)
  let res_fail_closed =
    Dream.test Test_utils.admin_app
      (bearer_request ~method_:`GET ~path:"/api/v1/me"
         "exlab_pat_not_a_real_token")
  in
  Alcotest.(check int)
    "Invalid Bearer token fails closed with 401 even with valid session" 401
    (Dream.status res_fail_closed |> Dream.status_to_int);
  Lwt.return ()

let test_token_timestamp_precision _switch () =
  let* _email, user_app =
    Test_utils.create_scoped_user ~prefix:"pat_prec" ~role_str:"project_user"
  in
  let* _, seed_json = mint_token ~app:user_app ~name:"Seed" () in
  let user_id = seed_json |> member "user_id" |> to_int in

  let now = Unix.time () in
  let _, prefix_a, hash_a = gen_random_token () in
  let _, prefix_b, hash_b = gen_random_token () in
  let exp_a = now +. 3600.0 in
  let exp_b = now +. 3601.0 in

  let insert_tok name prefix hash exp =
    match
      Lwt_main.run
        (Exlab_storage.Api_token.create ~user_id ~name ~token_prefix:prefix
           ~token_hash:hash
           ~scopes:[ Exlab_core.Api_token.Read ]
           ~expires_at:(Some exp) ~now)
    with
    | Ok tok -> tok.uid
    | Error e -> Alcotest.fail ("Insert failed: " ^ Caqti_error.show e)
  in
  let uid_a = insert_tok "Prec A" prefix_a hash_a exp_a in
  let uid_b = insert_tok "Prec B" prefix_b hash_b exp_b in

  let* list_res =
    Test_utils.assert_json_get ~handler:user_app ~path:"/api/v1/tokens"
      ~expected_status:200 "List tokens for precision check"
  in
  let* list_body = Dream.body list_res in
  let tokens = Yojson.Safe.from_string list_body |> member "data" |> to_list in
  let find_exp uid =
    List.find (fun t -> t |> member "uid" |> to_string = uid) tokens
    |> member "expires_at" |> to_float
  in
  let stored_a = find_exp uid_a in
  let stored_b = find_exp uid_b in
  Alcotest.(check (float 0.01))
    "Stored expires_at values preserve 1-second resolution" 1.0
    (stored_b -. stored_a);
  Lwt.return ()

let suite =
  [
    ( "API Tokens",
      [
        Alcotest_lwt.test_case "Mint PAT and authenticate GET /api/v1/me" `Quick
          test_mint_and_authenticate_me;
        Alcotest_lwt.test_case "PAT enforces role and project RBAC" `Quick
          test_pat_enforces_role_and_project_rbac;
        Alcotest_lwt.test_case
          "Scope enforcement and session-only sensitive routes" `Quick
          test_scope_enforcement_and_session_only_guards;
        Alcotest_lwt.test_case
          "List, revoke, last_used_at, expiry, and fail-closed Bearer" `Quick
          test_list_revoke_expiry_and_fail_closed;
        Alcotest_lwt.test_case "Token timestamps preserve sub-minute precision"
          `Quick test_token_timestamp_precision;
      ] );
  ]
