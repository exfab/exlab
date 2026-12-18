open Exlab_core

let media_point_testable =
  Alcotest.testable Analysis_run.pp_media_point Analysis_run.equal_media_point

let test_validate_create () =
  Alcotest.(check (result (pair string (pair string string)) string))
    "Trims and validates tool_name, storage_base_uri, and dataset_checksum"
    (Ok
       ( "PhenoTypic",
         ("gs://exfab/deliverables", "md5:GGtzyFMj+5yU4wGXM4i+KA==") ))
    (Analysis_run.validate_create ~tool_name:"  PhenoTypic  "
       ~storage_base_uri:"  gs://exfab/deliverables  "
       ~dataset_checksum:" md5:GGtzyFMj+5yU4wGXM4i+KA== ");
  Alcotest.(check bool)
    "Rejects empty storage_base_uri" true
    (Stdlib.Result.is_error
       (Analysis_run.validate_create ~tool_name:"PhenoTypic"
          ~storage_base_uri:"  " ~dataset_checksum:"md5:abc"));
  Alcotest.(check bool)
    "Rejects empty dataset_checksum" true
    (Stdlib.Result.is_error
       (Analysis_run.validate_create ~tool_name:"PhenoTypic"
          ~storage_base_uri:"s3://bucket/run" ~dataset_checksum:""))

let test_extract_plate_media () =
  let json =
    Yojson.Safe.from_string
      {|{
        "P-8-0209": [
          {"time": 3, "uri": "s3://lab/t3.png", "label": "72h", "media_type": "image"},
          {"time": 1, "uri": "s3://lab/t1.png"}
        ]
      }|}
  in
  let extracted =
    Analysis_run.extract_plate_media ~plate_short_id:"P-8-0209" (Some json)
  in
  Alcotest.(check (list media_point_testable))
    "Sorts media ascending by time and preserves optional label/media_type"
    [
      {
        time = 1;
        uri = "s3://lab/t1.png";
        label = None;
        media_type = None;
        signed_url = None;
      };
      {
        time = 3;
        uri = "s3://lab/t3.png";
        label = Some "72h";
        media_type = Some "image";
        signed_url = None;
      };
    ]
    extracted

let test_build_manifest_from_objects () =
  let objs : Object_storage.listed_object list =
    [
      {
        key = "data/UCR-033/deliverables/.pipeline-config.migration.lock";
        etag = "d41d8";
        size = 0;
      };
      {
        key = "data/UCR-033/deliverables/measurements.parquet";
        etag = "etag_meas";
        size = 50000;
      };
      {
        key =
          "data/UCR-033/deliverables/measurements_by_feature/MeasureShape.parquet";
        etag = "etag_shape";
        size = 10000;
      };
      {
        key = "data/UCR-033/deliverables/pipeline.json.pht-pipe";
        etag = "etag_pipe";
        size = 1200;
      };
      {
        key = "data/UCR-033/deliverables/overlays/ds1/img_02.png";
        etag = "etag_i2";
        size = 2000;
      };
      {
        key = "data/UCR-033/deliverables/overlays/ds1/img_01.png";
        etag = "etag_i1";
        size = 2000;
      };
    ]
  in
  let pipe_json =
    Yojson.Safe.from_string
      {|{"name": "UCR_033_GANODERMA_v1", "version": "0.18.1"}|}
  in
  let metadata_csv =
    "Metadata_ImageName,Metadata_Dataset,Metadata_PlateID,Metadata_SampleID\n\
     img_01,ds1,P-9-0001,UCR-033-0001-01\n\
     img_02,ds1,P-9-0001,UCR-033-0001-01\n"
  in
  let manifest =
    Analysis_run.build_manifest_from_objects
      ~folder_uri:"gs://exfab-data/data/UCR-033/deliverables"
      ~pipeline_config:pipe_json ~metadata_csv objs
  in
  Alcotest.(check string)
    "Auto-detects PhenoTypic from pipeline.json.pht-pipe" "PhenoTypic"
    manifest.tool_name;
  Alcotest.(check (option string))
    "Extracts pipeline_name from pipeline config" (Some "UCR_033_GANODERMA_v1")
    manifest.pipeline_name;
  Alcotest.(check (option string))
    "Extracts tool_version from pipeline config" (Some "0.18.1")
    manifest.tool_version;
  let open Yojson.Safe.Util in
  let artifact_keys = manifest.artifacts |> to_assoc |> List.map fst in
  Alcotest.(check bool)
    "Skips hidden .lock files" false
    (List.exists (fun k -> String.contains k '.') artifact_keys
    && List.exists
         (fun (_, v) -> Re.execp (Re.compile (Re.str ".lock")) (to_string v))
         (to_assoc manifest.artifacts));
  Alcotest.(check bool)
    "Excludes raw overlays/*.png from root artifacts tree" false
    (List.exists
       (fun (_, v) -> Re.execp (Re.compile (Re.str "img_01.png")) (to_string v))
       (to_assoc manifest.artifacts));
  let p_media =
    Analysis_run.extract_plate_media ~plate_short_id:"P-9-0001"
      manifest.plate_media
  in
  Alcotest.(check int)
    "Maps 2 overlay images onto plate P-9-0001" 2 (List.length p_media);
  Alcotest.(check string)
    "First media item is chronologically img_01.png"
    "gs://exfab-data/data/UCR-033/deliverables/overlays/ds1/img_01.png"
    (List.hd p_media).uri

let test_prefix_classifiers () =
  Alcotest.(check bool)
    "Matches .ome.zarr/" true
    (Analysis_run.is_zarr_prefix "data/ucr_029/run1/img_01.ome.zarr/");
  Alcotest.(check bool)
    "Matches .zarr/ case-insensitively" true
    (Analysis_run.is_zarr_prefix "data/ucr_029/Store.ZARR/");
  Alcotest.(check bool)
    "Does not match normal dir" false
    (Analysis_run.is_zarr_prefix "data/ucr_029/deliverables/");
  Alcotest.(check bool)
    "Skips dvc_store/" true
    (Analysis_run.is_skipped_dir_prefix "data/UCR-033/dvc_store/");
  Alcotest.(check bool)
    "Skips dvc_pointers/" true
    (Analysis_run.is_skipped_dir_prefix "data/UCR-033/dvc_pointers/");
  Alcotest.(check bool)
    "Skips __pycache__/" true
    (Analysis_run.is_skipped_dir_prefix "data/UCR-033/__pycache__/");
  Alcotest.(check bool)
    "Skips hidden .acr/ and .git/" true
    (Analysis_run.is_skipped_dir_prefix "data/UCR-033/.acr/"
    && Analysis_run.is_skipped_dir_prefix "data/UCR-033/.git/");
  Alcotest.(check bool)
    "Does not skip deliverables/" false
    (Analysis_run.is_skipped_dir_prefix "data/UCR-033/deliverables/")

let test_manifest_zarr_collapse_and_dvc_exclusion () =
  let open Yojson.Safe.Util in
  let objs : Object_storage.listed_object list =
    [
      {
        key = "data/ucr_033/dvc_store/files/md5/ab/cd1234";
        etag = "e_dvc";
        size = 500;
      };
      { key = "data/ucr_033/dvc_pointers/ptr.json"; etag = "e_ptr"; size = 100 };
      { key = "data/ucr_033/__pycache__/mod.pyc"; etag = "e_pyc"; size = 100 };
      { key = "data/ucr_033/.acr/meta.json"; etag = "e_acr"; size = 50 };
      {
        key = "data/ucr_033/deliverables/measurements.parquet";
        etag = "e_pq";
        size = 10000;
      };
      (* Simulate legacy flat Zarr objects passed directly -> should collapse *)
      {
        key = "data/ucr_033/run_a/img_01.ome.zarr/zarr.json";
        etag = "e_z1";
        size = 200;
      };
      {
        key = "data/ucr_033/run_a/img_01.ome.zarr/rgb/0/c.0.0.0";
        etag = "e_z2";
        size = 9000;
      };
    ]
  in
  let manifest =
    Analysis_run.build_manifest_from_objects
      ~folder_uri:"gs://exfab-data/data/ucr_033"
      ~zarr_stores:[ "data/ucr_033/run_a/img_02.ome.zarr/" ]
      objs
  in
  let arts = manifest.artifacts |> to_assoc in
  let art_uris = List.map (fun (_, v) -> to_string v) arts in
  Alcotest.(check bool)
    "Excludes dvc_store, dvc_pointers, __pycache__, .acr" false
    (List.exists
       (fun u ->
         Re.execp (Re.compile (Re.str "dvc_store")) u
         || Re.execp (Re.compile (Re.str "dvc_pointers")) u
         || Re.execp (Re.compile (Re.str "__pycache__")) u
         || Re.execp (Re.compile (Re.str ".acr")) u)
       art_uris);
  Alcotest.(check bool)
    "Excludes internal Zarr chunk files" false
    (List.exists
       (fun u ->
         Re.execp (Re.compile (Re.str "c.0.0.0")) u
         || Re.execp (Re.compile (Re.str "zarr.json")) u)
       art_uris);
  Alcotest.(check bool)
    "Includes collapsed img_01.ome.zarr store root" true
    (List.mem "gs://exfab-data/data/ucr_033/run_a/img_01.ome.zarr/" art_uris);
  Alcotest.(check bool)
    "Includes delimiter-discovered img_02.ome.zarr store root" true
    (List.mem "gs://exfab-data/data/ucr_033/run_a/img_02.ome.zarr/" art_uris);
  Alcotest.(check bool)
    "Includes regular measurements.parquet" true
    (List.mem "gs://exfab-data/data/ucr_033/deliverables/measurements.parquet"
       art_uris);
  let metrics = Option.get manifest.summary_metrics in
  Alcotest.(check int)
    "Records zarr_stores_count = 2" 2
    (metrics |> member "zarr_stores_count" |> to_int);

  (* Adding a 3rd store changes dataset_checksum deterministically *)
  let manifest_3 =
    Analysis_run.build_manifest_from_objects
      ~folder_uri:"gs://exfab-data/data/ucr_033"
      ~zarr_stores:
        [
          "data/ucr_033/run_a/img_02.ome.zarr/";
          "data/ucr_033/run_a/img_03.ome.zarr/";
        ]
      objs
  in
  Alcotest.(check bool)
    "Checksum changes when a Zarr store is added" true
    (manifest.dataset_checksum <> manifest_3.dataset_checksum)

let test_manifest_summarizes_large_zarr_runs () =
  let open Yojson.Safe.Util in
  let zarr_stores =
    List.init 250 (fun i ->
        let run_dir = if i < 125 then "run_a" else "run_b" in
        Printf.sprintf "data/ucr_029/EXPERIMENT/%s/img_%04d.ome.zarr/" run_dir i)
  in
  let manifest =
    Analysis_run.build_manifest_from_objects
      ~folder_uri:"gs://exfab-data/data/ucr_029/EXPERIMENT" ~zarr_stores []
  in
  let arts = manifest.artifacts |> to_assoc in
  let art_uris = List.map (fun (_, v) -> to_string v) arts in
  Alcotest.(check int)
    "Summarizes 250 Zarr stores into 2 parent folder entries in artifacts" 2
    (List.length arts);
  Alcotest.(check bool)
    "Contains run_a folder URI" true
    (List.mem "gs://exfab-data/data/ucr_029/EXPERIMENT/run_a/" art_uris);
  Alcotest.(check bool)
    "Contains run_b folder URI" true
    (List.mem "gs://exfab-data/data/ucr_029/EXPERIMENT/run_b/" art_uris);
  let metrics = Option.get manifest.summary_metrics in
  Alcotest.(check int)
    "Records full zarr_stores_count = 250" 250
    (metrics |> member "zarr_stores_count" |> to_int);

  (* Checksum still depends on individual store names *)
  let zarr_stores_alt =
    "data/ucr_029/EXPERIMENT/run_a/img_9999.ome.zarr/" :: List.tl zarr_stores
  in
  let manifest_alt =
    Analysis_run.build_manifest_from_objects
      ~folder_uri:"gs://exfab-data/data/ucr_029/EXPERIMENT"
      ~zarr_stores:zarr_stores_alt []
  in
  Alcotest.(check bool)
    "Checksum hashes individual collapsed stores even when summarized" true
    (manifest.dataset_checksum <> manifest_alt.dataset_checksum)

let suite =
  [
    ( "Analysis Run Core",
      [
        Alcotest.test_case "Validate create" `Quick test_validate_create;
        Alcotest.test_case "Extract and sort plate media" `Quick
          test_extract_plate_media;
        Alcotest.test_case "Build manifest from bucket objects" `Quick
          test_build_manifest_from_objects;
        Alcotest.test_case "Zarr & skipped directory prefix classifiers" `Quick
          test_prefix_classifiers;
        Alcotest.test_case "Collapse Zarr stores and exclude DVC/hidden dirs"
          `Quick test_manifest_zarr_collapse_and_dvc_exclusion;
        Alcotest.test_case "Summarize >200 Zarr stores by parent folder" `Quick
          test_manifest_summarizes_large_zarr_runs;
      ] );
  ]
