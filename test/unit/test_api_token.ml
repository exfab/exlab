(* test/unit/test_api_token.ml *)

open Alcotest
open Exlab_core.Api_token

let test_generate_and_hash () =
  let raw_32 = String.make 32 '\xab' in
  match Exlab_core.Api_token.generate ~random_bytes:raw_32 with
  | Error e -> fail ("Expected Ok from generate, got Error: " ^ e)
  | Ok (plaintext, token_prefix, token_hash) ->
      Alcotest.(check bool)
        "Plaintext starts with exlab_pat_" true
        (String.starts_with ~prefix:"exlab_pat_" plaintext);
      Alcotest.(check bool)
        "Plaintext is URL-safe (no +, /, =)" true
        (not
           (String.contains plaintext '+'
           || String.contains plaintext '/'
           || String.contains plaintext '='));
      Alcotest.(check bool)
        "Display prefix is prefix of plaintext and <= 16 chars" true
        (String.starts_with ~prefix:token_prefix plaintext
        && String.length token_prefix >= 12
        && String.length token_prefix <= 16);
      Alcotest.(check int)
        "SHA-256 hex digest is 64 chars" 64 (String.length token_hash);
      Alcotest.(check string)
        "hash_token matches generated token_hash" token_hash
        (Exlab_core.Api_token.hash_token plaintext)

let test_generate_rejects_short_entropy () =
  match Exlab_core.Api_token.generate ~random_bytes:"too_short" with
  | Ok _ -> fail "Expected Error for short random_bytes"
  | Error _ -> ()

let test_parse_bearer_header () =
  let check_parse label input expected =
    let actual = Exlab_core.Api_token.parse_bearer_header input in
    Alcotest.(check bool) label true (actual = expected)
  in
  check_parse "None -> Missing" None `Missing;
  check_parse "Empty string -> Malformed" (Some "") `Malformed;
  check_parse "Basic auth -> Malformed" (Some "Basic dXNlcjpwYXNz") `Malformed;
  check_parse "Bearer with no token -> Malformed" (Some "Bearer   ") `Malformed;
  check_parse "Bearer exlab_pat_abc -> Bearer" (Some "Bearer exlab_pat_abc123")
    (`Bearer "exlab_pat_abc123");
  check_parse "Case-insensitive bearer scheme -> Bearer"
    (Some "bearer exlab_pat_abc123") (`Bearer "exlab_pat_abc123");
  check_parse "Bearer with non-PAT token -> Bearer" (Some "Bearer some_other")
    (`Bearer "some_other")

let test_validate_create_defaults_and_errors () =
  let now = 1700000000.0 in
  (* Default scope = [Read], default expiry = 90 days *)
  (match
     Exlab_core.Api_token.validate_create ~name:"  Claude MCP  " ~scopes:None
       ~expires_in_days:None ~now
   with
  | Error e -> fail ("Expected Ok, got: " ^ e)
  | Ok (name, scopes, expires_at) ->
      Alcotest.(check string) "Trimmed name" "Claude MCP" name;
      Alcotest.(check (list string))
        "Default scope is read" [ "read" ]
        (List.map string_of_scope scopes);
      Alcotest.(check (option (float 0.001)))
        "Default 90 day expiry"
        (Some (now +. (90.0 *. 86400.0)))
        expires_at);

  (* Deduplicates valid scopes *)
  (match
     Exlab_core.Api_token.validate_create ~name:"Pipeline"
       ~scopes:(Some [ "read"; "read_write"; "read" ])
       ~expires_in_days:(Some 30) ~now
   with
  | Error e -> fail ("Expected Ok, got: " ^ e)
  | Ok (_, scopes, expires_at) ->
      Alcotest.(check (list string))
        "Deduplicated scopes" [ "read"; "read_write" ]
        (List.map string_of_scope scopes);
      Alcotest.(check (option (float 0.001)))
        "Custom 30 day expiry"
        (Some (now +. (30.0 *. 86400.0)))
        expires_at);

  (* Reject blank name, empty scopes, unknown scope, invalid expiry *)
  let check_err label res =
    match res with Ok _ -> fail (label ^ ": expected Error") | Error _ -> ()
  in
  check_err "Blank name"
    (Exlab_core.Api_token.validate_create ~name:"   " ~scopes:None
       ~expires_in_days:None ~now);
  check_err "Empty scopes list"
    (Exlab_core.Api_token.validate_create ~name:"Bot" ~scopes:(Some [])
       ~expires_in_days:None ~now);
  check_err "Unknown scope"
    (Exlab_core.Api_token.validate_create ~name:"Bot" ~scopes:(Some [ "admin" ])
       ~expires_in_days:None ~now);
  check_err "Zero expiry days"
    (Exlab_core.Api_token.validate_create ~name:"Bot" ~scopes:None
       ~expires_in_days:(Some 0) ~now);
  check_err "Expiry days > 365"
    (Exlab_core.Api_token.validate_create ~name:"Bot" ~scopes:None
       ~expires_in_days:(Some 400) ~now)

let test_is_active () =
  let now = 1700000000.0 in
  Alcotest.(check bool)
    "Unrevoked, non-expiring token is active" true
    (Exlab_core.Api_token.is_active ~now ~revoked_at:None ~expires_at:None);
  Alcotest.(check bool)
    "Unrevoked, future expiry is active" true
    (Exlab_core.Api_token.is_active ~now ~revoked_at:None
       ~expires_at:(Some (now +. 60.0)));
  Alcotest.(check bool)
    "Revoked token is inactive" false
    (Exlab_core.Api_token.is_active ~now
       ~revoked_at:(Some (now -. 1.0))
       ~expires_at:None);
  Alcotest.(check bool)
    "Expired token is inactive" false
    (Exlab_core.Api_token.is_active ~now ~revoked_at:None
       ~expires_at:(Some (now -. 1.0)))

let test_allows_http_method () =
  Alcotest.(check bool)
    "Read allows GET" true
    (Exlab_core.Api_token.allows_http_method [ Read ] "GET");
  Alcotest.(check bool)
    "Read allows HEAD" true
    (Exlab_core.Api_token.allows_http_method [ Read ] "HEAD");
  Alcotest.(check bool)
    "Read allows OPTIONS" true
    (Exlab_core.Api_token.allows_http_method [ Read ] "OPTIONS");
  Alcotest.(check bool)
    "Read denies POST" false
    (Exlab_core.Api_token.allows_http_method [ Read ] "POST");
  Alcotest.(check bool)
    "Read denies PUT" false
    (Exlab_core.Api_token.allows_http_method [ Read ] "PUT");
  Alcotest.(check bool)
    "Read denies PATCH" false
    (Exlab_core.Api_token.allows_http_method [ Read ] "PATCH");
  Alcotest.(check bool)
    "Read denies DELETE" false
    (Exlab_core.Api_token.allows_http_method [ Read ] "DELETE");
  Alcotest.(check bool)
    "Read_write allows POST" true
    (Exlab_core.Api_token.allows_http_method [ Read_write ] "POST");
  Alcotest.(check bool)
    "Read_write allows GET" true
    (Exlab_core.Api_token.allows_http_method [ Read_write ] "GET")

let suite =
  [
    ( "API Token",
      [
        test_case "Generate and hash token" `Quick test_generate_and_hash;
        test_case "Reject short entropy" `Quick
          test_generate_rejects_short_entropy;
        test_case "Parse Bearer header" `Quick test_parse_bearer_header;
        test_case "Validate create defaults and errors" `Quick
          test_validate_create_defaults_and_errors;
        test_case "Active / revoked / expired checks" `Quick test_is_active;
        test_case "HTTP method scope checks" `Quick test_allows_http_method;
      ] );
  ]
