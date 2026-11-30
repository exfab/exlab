open Alcotest
open Exlab_core.Types
open Test_helpers

let unit_t = testable pp_storage_unit equal_storage_unit
let location_t = testable pp_storage_location equal_storage_location
let template_t = testable pp_storage_unit_template equal_storage_unit_template

let make_unit ~unit_type ~layout_kind ?layout_rows ?layout_cols () :
    storage_unit =
  {
    id = 1;
    uid = "unit-001";
    short_id = "LOC-0001";
    name = "Cryobox 1";
    unit_type;
    parent_id = None;
    parent_slot = None;
    layout_kind;
    layout_rows;
    layout_cols;
    notes = None;
    metadata = None;
    created_at = 1000.0;
    updated_at = 2000.0;
  }

let test_roundtrips () =
  let u =
    make_unit ~unit_type:Box ~layout_kind:Grid ~layout_rows:9 ~layout_cols:9 ()
  in
  check_roundtrip unit_t yojson_of_storage_unit storage_unit_of_yojson
    "storage_unit JSON roundtrip" u;
  let loc : storage_location =
    {
      id = 7;
      uid = "loc-007";
      plate_id = 42;
      storage_unit_id = 1;
      slot = Some "B4";
      notes = Some "Master stock";
      metadata = None;
      created_at = 1000.0;
      updated_at = 2000.0;
    }
  in
  check_roundtrip location_t yojson_of_storage_location
    storage_location_of_yojson "storage_location JSON roundtrip" loc;
  List.iter
    (fun (tmpl : storage_unit_template) ->
      check_roundtrip template_t yojson_of_storage_unit_template
        storage_unit_template_of_yojson
        ("template roundtrip: " ^ tmpl.name)
        tmpl)
    Exlab_core.Storage_location.default_templates

let test_short_id_and_path () =
  check string "LOC-0001" "LOC-0001"
    (Exlab_core.Storage_location.generate_short_id ~seq:1);
  check string "LOC-0042" "LOC-0042"
    (Exlab_core.Storage_location.generate_short_id ~seq:42);
  let path =
    [
      { id = 1; short_id = "LOC-0001"; name = "ExFAB Lab"; unit_type = Lab };
      {
        id = 2;
        short_id = "LOC-0002";
        name = "-80C Freezer 1";
        unit_type = Freezer;
      };
      { id = 3; short_id = "LOC-0003"; name = "Cryobox 4"; unit_type = Box };
    ]
  in
  check string "Formats breadcrumb path"
    "ExFAB Lab › -80C Freezer 1 › Cryobox 4"
    (Exlab_core.Storage_location.format_path path);
  check string "Formats compact short_id path" "LOC-0001 / LOC-0002 / LOC-0003"
    (Exlab_core.Storage_location.format_short_path path)

let test_hierarchy_validation () =
  let valid ~parent ~child =
    check (result unit string)
      (Printf.sprintf "Allows %s -> %s"
         (Option.fold ~none:"root" ~some:string_of_storage_unit_type parent)
         (string_of_storage_unit_type child))
      (Ok ())
      (Exlab_core.Storage_location.validate_hierarchy ~parent_type:parent
         ~child_type:child)
  in
  let invalid ~parent ~child =
    match
      Exlab_core.Storage_location.validate_hierarchy ~parent_type:parent
        ~child_type:child
    with
    | Error _ -> check pass "Rejects invalid hierarchy" true true
    | Ok () -> fail "Should have rejected invalid hierarchy"
  in
  valid ~parent:None ~child:Lab;
  valid ~parent:None ~child:Freezer;
  valid ~parent:(Some Lab) ~child:Freezer;
  valid ~parent:(Some Freezer) ~child:Shelf;
  valid ~parent:(Some Freezer) ~child:Box;
  valid ~parent:(Some Shelf) ~child:Rack;
  valid ~parent:(Some Shelf) ~child:Box;
  valid ~parent:(Some Rack) ~child:Box;
  invalid ~parent:(Some Lab) ~child:Lab;
  invalid ~parent:(Some Freezer) ~child:Lab;
  invalid ~parent:(Some Box) ~child:Freezer;
  invalid ~parent:(Some Rack) ~child:Shelf;
  invalid ~parent:(Some Box) ~child:Box;
  check bool "Lab cannot directly hold containers" false
    (Exlab_core.Storage_location.can_hold_containers Lab);
  check bool "Freezer can hold containers" true
    (Exlab_core.Storage_location.can_hold_containers Freezer);
  check bool "Box can hold containers" true
    (Exlab_core.Storage_location.can_hold_containers Box)

let test_layout_validation () =
  let check_ok kind rows cols expected =
    check
      (result (pair (option int) (option int)) string)
      "Valid layout" (Ok expected)
      (Exlab_core.Storage_location.validate_layout ~layout_kind:kind
         ~layout_rows:rows ~layout_cols:cols)
  in
  let check_err kind rows cols =
    match
      Exlab_core.Storage_location.validate_layout ~layout_kind:kind
        ~layout_rows:rows ~layout_cols:cols
    with
    | Error _ -> check pass "Rejects invalid layout" true true
    | Ok _ -> fail "Should reject invalid layout"
  in
  check_ok Unslotted None None (None, None);
  check_ok Grid (Some 9) (Some 9) (Some 9, Some 9);
  check_ok Grid (Some 10) (Some 10) (Some 10, Some 10);
  check_ok Grid (Some 8) (Some 12) (Some 8, Some 12);
  check_ok Stack (Some 12) None (Some 12, None);
  check_err Grid (Some 0) (Some 9);
  check_err Grid (Some 27) (Some 9);
  check_err Grid (Some 9) None;
  check_err Stack None None;
  check_err Stack (Some 0) None;
  check_err Stack (Some 201) None

let test_slot_normalization () =
  let box_9x9 =
    make_unit ~unit_type:Box ~layout_kind:Grid ~layout_rows:9 ~layout_cols:9 ()
  in
  check
    (result (option string) string)
    "Canonicalizes lowercase padded grid slot" (Ok (Some "B4"))
    (Exlab_core.Storage_location.normalize_slot ~unit:box_9x9 (Some "  b04  "));
  check
    (result (option string) string)
    "Row-major index 1 -> A1" (Ok (Some "A1"))
    (Exlab_core.Storage_location.normalize_slot ~unit:box_9x9 (Some "1"));
  check
    (result (option string) string)
    "Row-major index 9 -> A9" (Ok (Some "A9"))
    (Exlab_core.Storage_location.normalize_slot ~unit:box_9x9 (Some "9"));
  check
    (result (option string) string)
    "Row-major index 10 -> B1" (Ok (Some "B1"))
    (Exlab_core.Storage_location.normalize_slot ~unit:box_9x9 (Some "10"));
  check
    (result (option string) string)
    "Row-major index 81 -> I9" (Ok (Some "I9"))
    (Exlab_core.Storage_location.normalize_slot ~unit:box_9x9 (Some "81"));
  check bool "Rejects out-of-bounds grid slot J1" true
    (Result.is_error
       (Exlab_core.Storage_location.normalize_slot ~unit:box_9x9 (Some "J1")));
  check bool "Rejects out-of-bounds index 82" true
    (Result.is_error
       (Exlab_core.Storage_location.normalize_slot ~unit:box_9x9 (Some "82")));
  check bool "Rejects missing slot on gridded box" true
    (Result.is_error
       (Exlab_core.Storage_location.normalize_slot ~unit:box_9x9 None));

  let rack_12 =
    make_unit ~unit_type:Rack ~layout_kind:Stack ~layout_rows:12 ()
  in
  check
    (result (option string) string)
    "Canonicalizes stack slot 'Slot 03' -> '3'" (Ok (Some "3"))
    (Exlab_core.Storage_location.normalize_slot ~unit:rack_12 (Some " Slot 03 "));
  check bool "Rejects stack slot 13" true
    (Result.is_error
       (Exlab_core.Storage_location.normalize_slot ~unit:rack_12 (Some "13")));
  check bool "Rejects stack slot 0" true
    (Result.is_error
       (Exlab_core.Storage_location.normalize_slot ~unit:rack_12 (Some "0")));

  let shelf = make_unit ~unit_type:Shelf ~layout_kind:Unslotted () in
  check
    (result (option string) string)
    "Unslotted accepts None" (Ok None)
    (Exlab_core.Storage_location.normalize_slot ~unit:shelf None);
  check
    (result (option string) string)
    "Unslotted trims optional label" (Ok (Some "Front Left"))
    (Exlab_core.Storage_location.normalize_slot ~unit:shelf
       (Some "  Front Left  "))

let suite =
  [
    ( "Storage Location Core",
      [
        test_case "JSON Roundtrips" `Quick test_roundtrips;
        test_case "Short ID and Path Formatting" `Quick test_short_id_and_path;
        test_case "Hierarchy Rules" `Quick test_hierarchy_validation;
        test_case "Layout Validation" `Quick test_layout_validation;
        test_case "Slot Normalization" `Quick test_slot_normalization;
      ] );
  ]
