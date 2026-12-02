(* Integration tests for Strain & Phenotyping Analytics API. *)

let handler = Test_utils.admin_app

let unique_tag prefix =
  Printf.sprintf "%s_%d_%d" prefix
    (int_of_float (Unix.gettimeofday () *. 1000.0))
    (Random.int 1000000)

let create_project name =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let* res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
      ~body:(Printf.sprintf {|{"name": %S, "status": "Active"}|} name)
      ~expected_status:201 ("Create project " ^ name)
  in
  let* body = Dream.body res in
  let json = Yojson.Safe.from_string body in
  Lwt.return
    (json |> member "id" |> to_int, json |> member "short_id" |> to_string)

let create_strain ~genus ~species ~strain_name ?domain ?taxonomic_group () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let fields =
    [
      ("genus", `String genus);
      ("species", `String species);
      ("strain_name", `String strain_name);
    ]
    @ (match domain with Some d -> [ ("domain", `String d) ] | None -> [])
    @
    match taxonomic_group with
    | Some g -> [ ("taxonomic_group", `String g) ]
    | None -> []
  in
  let* res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/strains"
      ~body:(Yojson.Safe.to_string (`Assoc fields))
      ~expected_status:201
      ("Create strain " ^ strain_name)
  in
  let* body = Dream.body res in
  Lwt.return (Yojson.Safe.from_string body |> member "id" |> to_int)

let create_sample ~project_id ~category ?strain_id ?parent_sample_id () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let fields =
    [
      ("sample_type", `String "Liquid Cell Culture");
      ("category", `String category);
    ]
    @ (match strain_id with
      | Some sid -> [ ("strain_id", `Int sid) ]
      | None -> [])
    @
    match parent_sample_id with
    | Some pid -> [ ("parent_sample_id", `Int pid) ]
    | None -> []
  in
  let* res =
    Test_utils.assert_json_post ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%d/samples" project_id)
      ~body:(Yojson.Safe.to_string (`Assoc fields))
      ~expected_status:201 "Create sample"
  in
  let* body = Dream.body res in
  Lwt.return (Yojson.Safe.from_string body |> member "id" |> to_int)

let test_single_project_strain_and_species_summary _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlS1" in
  let* proj_id, proj_short = create_project (tag ^ " Project") in
  let* yeast_id =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_RM1") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* bact_id =
    create_strain ~genus:"Bradyrhizobium" ~species:"canariense"
      ~strain_name:(tag ^ "_BC1") ~domain:"Bacteria" ()
  in
  (* Create two duplicate Source tubes for the same yeast strain + one for bacteria *)
  let* _ =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:yeast_id ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:yeast_id ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:bact_id ()
  in

  let* res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf "/api/v1/analytics/strains-summary?project_id=%d"
           proj_id)
      ~expected_status:200 "GET strains-summary for single project"
  in
  let* body = Dream.body res in
  let json = Yojson.Safe.from_string body in

  let totals = json |> member "totals" in
  Alcotest.(check int)
    "Deduplicates duplicate source tubes into 2 unique strains" 2
    (totals |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Reports 2 distinct species" 2
    (totals |> member "distinct_species" |> to_int);
  Alcotest.(check int)
    "Counts all 3 source samples" 3
    (totals |> member "source_samples" |> to_int);

  let groups = json |> member "by_organism_group" |> to_list in
  Alcotest.(check int) "Two organism groups present" 2 (List.length groups);
  let find_group name =
    List.find (fun g -> g |> member "name" |> to_string = name) groups
  in
  let yeast_grp = find_group "Yeast" in
  Alcotest.(check int)
    "Yeast group has 1 unique strain" 1
    (yeast_grp |> member "unique_strains" |> to_int);
  let yeast_species = yeast_grp |> member "species_breakdown" |> to_list in
  Alcotest.(check int) "Yeast has 1 species row" 1 (List.length yeast_species);
  Alcotest.(check string)
    "Yeast species formatted as genus + species" "Rhodotorula mucilaginosa"
    (List.hd yeast_species |> member "species" |> to_string);
  Alcotest.(check (list string))
    "Yeast species lists project short_id" [ proj_short ]
    (List.hd yeast_species |> member "projects" |> to_list |> List.map to_string);

  let bact_grp = find_group "Bacteria" in
  Alcotest.(check int)
    "Bacteria group falls back to domain when taxonomic_group is null" 1
    (bact_grp |> member "unique_strains" |> to_int);
  let bact_species = bact_grp |> member "species_breakdown" |> to_list in
  Alcotest.(check string)
    "Bacteria species formatted as genus + species" "Bradyrhizobium canariense"
    (List.hd bact_species |> member "species" |> to_string);
  Lwt.return ()

let test_cross_project_deduplication_and_shared_strains _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlS2" in
  let* proj_a_id, proj_a_short = create_project (tag ^ " Subset Proj") in
  let* proj_b_id, proj_b_short = create_project (tag ^ " Superset Proj") in
  let* shared_strain =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_Shared") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* extra_strain =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_Extra") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* _ =
    create_sample ~project_id:proj_a_id ~category:"Source"
      ~strain_id:shared_strain ()
  in
  let* _ =
    create_sample ~project_id:proj_b_id ~category:"Source"
      ~strain_id:shared_strain ()
  in
  let* _ =
    create_sample ~project_id:proj_b_id ~category:"Source"
      ~strain_id:extra_strain ()
  in

  let* res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf "/api/v1/analytics/strains-summary?project_id=%s,%s"
           proj_a_short proj_b_short)
      ~expected_status:200 "GET summary across overlapping projects by short_id"
  in
  let* body = Dream.body res in
  let json = Yojson.Safe.from_string body in

  let totals = json |> member "totals" in
  Alcotest.(check int)
    "Deduplicated total counts shared strain once (2, not 3)" 2
    (totals |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Reports 1 strain shared across multiple projects" 1
    (totals |> member "shared_strains_across_projects" |> to_int);
  Alcotest.(check int)
    "Projects count is 2" 2
    (totals |> member "projects_count" |> to_int);

  let by_project = json |> member "by_project" |> to_list in
  Alcotest.(check int) "by_project has 2 rows" 2 (List.length by_project);
  let find_proj sid =
    List.find
      (fun p -> p |> member "project_short_id" |> to_string = sid)
      by_project
  in
  let pa = find_proj proj_a_short in
  let pb = find_proj proj_b_short in
  Alcotest.(check int)
    "Project A has 1 unique strain" 1
    (pa |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Project A has 1 shared strain" 1
    (pa |> member "shared_strains" |> to_int);
  Alcotest.(check int)
    "Project B has 2 unique strains" 2
    (pb |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Project B has 1 shared strain" 1
    (pb |> member "shared_strains" |> to_int);

  let yeast =
    json |> member "by_organism_group" |> to_list
    |> List.find (fun g -> g |> member "name" |> to_string = "Yeast")
  in
  let sp = yeast |> member "species_breakdown" |> to_list |> List.hd in
  Alcotest.(check int)
    "Species deduplicates shared strain across projects" 2
    (sp |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Species lists both projects" 2
    (sp |> member "projects" |> to_list |> List.length);
  Lwt.return ()

let test_category_scope_and_archived_filtering _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlS3" in
  let* proj_id, _ = create_project (tag ^ " Scope Proj") in
  let* s1 =
    create_strain ~genus:"Neurospora" ~species:"crassa"
      ~strain_name:(tag ^ "_NC1") ~domain:"Fungi"
      ~taxonomic_group:"Filamentous Fungi" ()
  in
  let* s2 =
    create_strain ~genus:"Ganoderma" ~species:"sessile"
      ~strain_name:(tag ^ "_GS1") ~domain:"Fungi"
      ~taxonomic_group:"Filamentous Fungi" ()
  in
  let* s3 =
    create_strain ~genus:"Trametes" ~species:"versicolor"
      ~strain_name:(tag ^ "_TV1") ~domain:"Fungi"
      ~taxonomic_group:"Filamentous Fungi" ()
  in

  let* src1 =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:s1 ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Experimental"
      ~parent_sample_id:src1 ~strain_id:s1 ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Experimental"
      ~parent_sample_id:src1 ~strain_id:s1 ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:s2 ()
  in
  let* arch_sample_id =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:s3 ()
  in
  let* _ =
    Test_utils.assert_json_delete ~handler
      ~path:(Printf.sprintf "/api/v1/samples/%d" arch_sample_id)
      ~expected_status:204 "Archive sample for strain 3"
  in

  (* 1. Default: excludes archived, reports Source & Experimental side-by-side *)
  let* def_res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf "/api/v1/analytics/strains-summary?project_id=%d"
           proj_id)
      ~expected_status:200 "GET default summary"
  in
  let* def_body = Dream.body def_res in
  let def_t = Yojson.Safe.from_string def_body |> member "totals" in
  Alcotest.(check int)
    "Default excludes archived strain (2)" 2
    (def_t |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Default source_strains = 2" 2
    (def_t |> member "source_strains" |> to_int);
  Alcotest.(check int)
    "Default experimental_strains = 1" 1
    (def_t |> member "experimental_strains" |> to_int);
  Alcotest.(check int)
    "Default source_samples = 2" 2
    (def_t |> member "source_samples" |> to_int);
  Alcotest.(check int)
    "Default experimental_samples = 2" 2
    (def_t |> member "experimental_samples" |> to_int);

  (* 2. category=Experimental: only strain 1 *)
  let* exp_res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%d&category=Experimental"
           proj_id)
      ~expected_status:200 "GET Experimental-only summary"
  in
  let* exp_body = Dream.body exp_res in
  let exp_t = Yojson.Safe.from_string exp_body |> member "totals" in
  Alcotest.(check int)
    "Experimental scope reports 1 strain" 1
    (exp_t |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Experimental scope reports 0 source_samples" 0
    (exp_t |> member "source_samples" |> to_int);
  Alcotest.(check int)
    "Experimental scope reports 2 experimental_samples" 2
    (exp_t |> member "experimental_samples" |> to_int);

  (* 3. category=Source: 2 strains, 0 experimental_samples *)
  let* src_res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%d&category=Source"
           proj_id)
      ~expected_status:200 "GET Source-only summary"
  in
  let* src_body = Dream.body src_res in
  let src_t = Yojson.Safe.from_string src_body |> member "totals" in
  Alcotest.(check int)
    "Source scope reports 2 strains" 2
    (src_t |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Source scope reports 0 experimental_samples" 0
    (src_t |> member "experimental_samples" |> to_int);

  (* 4. include_archived=true restores strain 3 *)
  let* arch_res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%d&include_archived=true"
           proj_id)
      ~expected_status:200 "GET summary with include_archived=true"
  in
  let* arch_body = Dream.body arch_res in
  let arch_t = Yojson.Safe.from_string arch_body |> member "totals" in
  Alcotest.(check int)
    "include_archived=true includes archived strain (3)" 3
    (arch_t |> member "unique_strains" |> to_int);
  Lwt.return ()

let test_domain_rollup_and_classification_coverage _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlS4" in
  let* proj_id, _ = create_project (tag ^ " Domain Proj") in
  let* yeast_id =
    create_strain ~genus:"Rhodotorula" ~species:"toruloides"
      ~strain_name:(tag ^ "_RT1") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* fil_id =
    create_strain ~genus:"Neurospora" ~species:"crassa"
      ~strain_name:(tag ^ "_NC1") ~domain:"Fungi"
      ~taxonomic_group:"Filamentous Fungi" ()
  in
  let* unassigned_id =
    create_strain ~genus:"Unknown" ~species:"Unknown"
      ~strain_name:(tag ^ "_UNK1") ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:yeast_id ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:fil_id ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Source"
      ~strain_id:unassigned_id ()
  in
  (* Community-linked Source sample should NOT be flagged as missing a strain *)
  let* comm_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/communities"
      ~body:(Printf.sprintf {|{"name": "%s Synthetic Community"}|} tag)
      ~expected_status:201 "Create synthetic community"
  in
  let* comm_body = Dream.body comm_res in
  let comm_id = Yojson.Safe.from_string comm_body |> member "id" |> to_int in
  let* _ =
    Test_utils.assert_json_post ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%d/samples" proj_id)
      ~body:
        (Printf.sprintf
           {|{"sample_type": "Liquid Cell Culture", "category": "Source", "community_id": %d}|}
           comm_id)
      ~expected_status:201 "Create community source sample"
  in

  let* res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf "/api/v1/analytics/strains-summary?project_id=%d"
           proj_id)
      ~expected_status:200 "GET domain & coverage summary"
  in
  let* body = Dream.body res in
  let json = Yojson.Safe.from_string body in

  let by_domain = json |> member "by_domain" |> to_list in
  Alcotest.(check int)
    "Two domain buckets (Fungi, Unassigned)" 2 (List.length by_domain);
  let find_dom name =
    List.find (fun d -> d |> member "name" |> to_string = name) by_domain
  in
  let fungi = find_dom "Fungi" in
  Alcotest.(check int)
    "Fungi domain merges Yeast + Filamentous Fungi into 2 unique strains" 2
    (fungi |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Fungi domain has 2 distinct species" 2
    (fungi |> member "distinct_species" |> to_int);
  let unass = find_dom "Unassigned" in
  Alcotest.(check int)
    "Unassigned domain has 1 strain" 1
    (unass |> member "unique_strains" |> to_int);

  let cov = json |> member "coverage" in
  Alcotest.(check int)
    "linked_strains = 3" 3
    (cov |> member "linked_strains" |> to_int);
  Alcotest.(check int)
    "strains_missing_domain = 1" 1
    (cov |> member "strains_missing_domain" |> to_int);
  Alcotest.(check int)
    "strains_missing_species = 1 (Unknown)" 1
    (cov |> member "strains_missing_species" |> to_int);
  Alcotest.(check int)
    "Community sample is not counted as missing strain (samples_without_strain \
     = 0)"
    0
    (cov |> member "samples_without_strain" |> to_int);
  Lwt.return ()

let test_plates_and_occupied_wells_exclude_cryovials _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlS5" in
  let* proj_id, proj_short = create_project (tag ^ " Plate Proj") in
  let* st_id =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_RM1") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* s1 =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:st_id ()
  in
  let* s2 =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:st_id ()
  in

  (* 1. Active 96-well Plate with 2 occupied wells *)
  let* plate_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/plates"
      ~body:
        (Printf.sprintf
           {|{"name": "%s Plate", "project_id": %d, "plate_format": "96-well", "container_type": "Plate"}|}
           tag proj_id)
      ~expected_status:201 "Create 96-well plate"
  in
  let* plate_body = Dream.body plate_res in
  let plate_id = Yojson.Safe.from_string plate_body |> member "id" |> to_int in
  let* _ =
    Test_utils.assert_json_patch ~handler
      ~path:(Printf.sprintf "/api/v1/plates/%d/wells/A1" plate_id)
      ~body:(Printf.sprintf {|{"sample_id": %d}|} s1)
      ~expected_status:200 "Assign A1"
  in
  let* _ =
    Test_utils.assert_json_patch ~handler
      ~path:(Printf.sprintf "/api/v1/plates/%d/wells/A2" plate_id)
      ~body:(Printf.sprintf {|{"sample_id": %d}|} s2)
      ~expected_status:200 "Assign A2"
  in

  (* 2. 1-well Cryovial (storage tube) should NOT be counted in plates_count or occupied_wells_count *)
  let* _ =
    Test_utils.assert_json_post ~handler
      ~path:(Printf.sprintf "/api/v1/samples/%d/cryovials" s1)
      ~body:(Printf.sprintf {|{"name": "%s Cryo"}|} tag)
      ~expected_status:201 "Create Cryovial"
  in

  (* 3. Archived plate should be excluded by default *)
  let* arch_plate_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/plates"
      ~body:
        (Printf.sprintf
           {|{"name": "%s Archived Plate", "project_id": %d, "plate_format": "96-well"}|}
           tag proj_id)
      ~expected_status:201 "Create plate to archive"
  in
  let* arch_plate_body = Dream.body arch_plate_res in
  let arch_plate_id =
    Yojson.Safe.from_string arch_plate_body |> member "id" |> to_int
  in
  let* _ =
    Test_utils.assert_json_delete ~handler
      ~path:(Printf.sprintf "/api/v1/plates/%d" arch_plate_id)
      ~expected_status:204 "Archive extra plate"
  in

  let* res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf "/api/v1/analytics/strains-summary?project_id=%s"
           proj_short)
      ~expected_status:200 "GET summary with plate metrics"
  in
  let* body = Dream.body res in
  let json = Yojson.Safe.from_string body in
  let t = json |> member "totals" in
  let p = json |> member "by_project" |> to_list |> List.hd in
  Alcotest.(check int)
    "totals.plates_count counts Plate containers only (1)" 1
    (t |> member "plates_count" |> to_int);
  Alcotest.(check int)
    "totals.occupied_wells_count excludes cryovial A1 (2)" 2
    (t |> member "occupied_wells_count" |> to_int);
  Alcotest.(check int)
    "project.plates_count = 1" 1
    (p |> member "plates_count" |> to_int);
  Alcotest.(check int)
    "project.occupied_wells_count = 2" 2
    (p |> member "occupied_wells_count" |> to_int);
  Lwt.return ()

let test_canonical_analysis_runs_images_and_colonies_imaged _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlS6" in
  let* proj_a_id, proj_a_short = create_project (tag ^ " Imaged Proj") in
  let* proj_b_id, proj_b_short = create_project (tag ^ " Unimaged Proj") in
  let* yeast_id =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_RM1") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* bact_id =
    create_strain ~genus:"Bradyrhizobium" ~species:"canariense"
      ~strain_name:(tag ^ "_BC1") ~domain:"Bacteria" ()
  in
  let* s_y1 =
    create_sample ~project_id:proj_a_id ~category:"Source" ~strain_id:yeast_id
      ()
  in
  let* s_b1 =
    create_sample ~project_id:proj_a_id ~category:"Source" ~strain_id:bact_id ()
  in
  let* _ =
    create_sample ~project_id:proj_b_id ~category:"Source" ~strain_id:bact_id ()
  in

  (* Create Plate 1 in Project A with 2 yeast wells (A1, A2) + 1 bacteria well (B1) = 3 colonies/plate *)
  let* plate_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/plates"
      ~body:
        (Printf.sprintf
           {|{"name": "%s Imaged Plate", "project_id": %d, "plate_format": "96-well"}|}
           tag proj_a_id)
      ~expected_status:201 "Create imaged plate"
  in
  let* plate_body = Dream.body plate_res in
  let plate_json = Yojson.Safe.from_string plate_body in
  let plate_id = plate_json |> member "id" |> to_int in
  let plate_short = plate_json |> member "short_id" |> to_string in
  let assign well sid =
    Test_utils.assert_json_patch ~handler
      ~path:(Printf.sprintf "/api/v1/plates/%d/wells/%s" plate_id well)
      ~body:(Printf.sprintf {|{"sample_id": %d}|} sid)
      ~expected_status:200 ("Assign " ^ well)
  in
  let* _ = assign "A1" s_y1 in
  let* _ = assign "A2" s_y1 in
  let* _ = assign "B1" s_b1 in

  let register_run ~tool_name ~checksum ~n_images =
    let pts =
      List.init n_images (fun i ->
          `Assoc
            [
              ("time", `Int (i + 1));
              ( "uri",
                `String
                  (Printf.sprintf "gs://lab-data/run/%s_%d.cr3" checksum i) );
              ("media_type", `String "image");
            ])
    in
    let body =
      `Assoc
        [
          ("tool_name", `String tool_name);
          ("storage_base_uri", `String ("gs://lab-data/runs/" ^ checksum));
          ("dataset_checksum", `String ("sha256:" ^ checksum));
          ("artifacts", `Assoc []);
          ("plate_media", `Assoc [ (plate_short, `List pts) ]);
        ]
      |> Yojson.Safe.to_string
    in
    Test_utils.assert_json_post ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%s/analysis-runs" proj_a_short)
      ~body ~expected_status:201 ("Register " ^ tool_name)
  in
  (* v1 of S&P Imager (10 images) will become non-canonical once v2 (3 images) is registered *)
  let* _ =
    register_run ~tool_name:"S&P Imager" ~checksum:"imager_v1" ~n_images:10
  in
  let* _ =
    register_run ~tool_name:"S&P Imager" ~checksum:"imager_v2" ~n_images:3
  in
  (* Canonical PhenoTypic overlay run (2 images) on the same plate *)
  let* _ =
    register_run ~tool_name:"PhenoTypic" ~checksum:"pheno_v1" ~n_images:2
  in

  (* 1. Default query prefers S&P Imager (no cross-tool double counting, ignores non-canonical v1) *)
  let* res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf "/api/v1/analytics/strains-summary?project_id=%s,%s"
           proj_a_short proj_b_short)
      ~expected_status:200 "GET summary with canonical analysis runs"
  in
  let* body = Dream.body res in
  let json = Yojson.Safe.from_string body in
  let totals = json |> member "totals" in
  Alcotest.(check int)
    "totals.registered_images uses canonical S&P Imager only (3)" 3
    (totals |> member "registered_images" |> to_int);
  Alcotest.(check int)
    "totals.colonies_imaged = 3 images * 3 occupied wells = 9" 9
    (totals |> member "colonies_imaged" |> to_int);

  let by_proj = json |> member "by_project" |> to_list in
  let find_proj sid =
    List.find
      (fun p -> p |> member "project_short_id" |> to_string = sid)
      by_proj
  in
  let pa = find_proj proj_a_short in
  let pb = find_proj proj_b_short in
  Alcotest.(check string)
    "Project A selects S&P Imager as primary_media_tool" "S&P Imager"
    (pa |> member "primary_media_tool" |> to_string);
  Alcotest.(check int)
    "Project A exposes both canonical_runs" 2
    (pa |> member "canonical_runs" |> to_list |> List.length);
  Alcotest.(check bool)
    "Project B with no runs reports null registered_images" true
    (pb |> member "registered_images" = `Null);

  let groups = json |> member "by_organism_group" |> to_list in
  let find_grp name =
    List.find (fun g -> g |> member "name" |> to_string = name) groups
  in
  let yeast = find_grp "Yeast" in
  let bact = find_grp "Bacteria" in
  Alcotest.(check int)
    "Yeast colonies_imaged = 3 images * 2 yeast wells = 6" 6
    (yeast |> member "colonies_imaged" |> to_int);
  Alcotest.(check int)
    "Bacteria colonies_imaged = 3 images * 1 bacteria well = 3" 3
    (bact |> member "colonies_imaged" |> to_int);
  let yeast_sp = yeast |> member "species_breakdown" |> to_list |> List.hd in
  Alcotest.(check int)
    "Species colonies_imaged = 6" 6
    (yeast_sp |> member "colonies_imaged" |> to_int);

  (* 2. Explicit ?media_tool=PhenoTypic selects PhenoTypic run instead *)
  let* pt_res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%s&media_tool=PhenoTypic"
           proj_a_short)
      ~expected_status:200 "GET summary with explicit media_tool=PhenoTypic"
  in
  let* pt_body = Dream.body pt_res in
  let pt_json = Yojson.Safe.from_string pt_body in
  Alcotest.(check int)
    "Explicit media_tool=PhenoTypic reports 2 images" 2
    (pt_json |> member "totals" |> member "registered_images" |> to_int);
  Alcotest.(check int)
    "Explicit media_tool=PhenoTypic reports 6 colonies_imaged" 6
    (pt_json |> member "totals" |> member "colonies_imaged" |> to_int);
  Lwt.return ()

let test_rbac_project_scoping_and_query_validation _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlS7" in
  let* proj_a_id, proj_a_short = create_project (tag ^ " Scoped A") in
  let* proj_b_id, proj_b_short = create_project (tag ^ " Secret B") in
  let* st_a =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_A") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* st_b =
    create_strain ~genus:"Bradyrhizobium" ~species:"canariense"
      ~strain_name:(tag ^ "_B") ~domain:"Bacteria" ()
  in
  let* _ =
    create_sample ~project_id:proj_a_id ~category:"Source" ~strain_id:st_a ()
  in
  let* _ =
    create_sample ~project_id:proj_b_id ~category:"Source" ~strain_id:st_b ()
  in

  let* user_a_email, user_a_app =
    Test_utils.create_scoped_user ~prefix:"anl_user_a" ~role_str:"project_user"
  in
  let* _ =
    Test_utils.assert_json_post ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_a_short)
      ~body:(Printf.sprintf {|{"email": %S}|} user_a_email)
      ~expected_status:204 "Assign user A to Project A"
  in

  (* 1. Unfiltered summary for user A sees ONLY Project A *)
  let* res_a =
    Test_utils.assert_json_get ~handler:user_a_app
      ~path:"/api/v1/analytics/strains-summary" ~expected_status:200
      "User A unfiltered summary succeeds"
  in
  let* body_a = Dream.body res_a in
  let json_a = Yojson.Safe.from_string body_a in
  Alcotest.(check int)
    "User A only sees 1 assigned project" 1
    (json_a |> member "totals" |> member "projects_count" |> to_int);
  Alcotest.(check int)
    "User A only sees 1 strain from assigned project" 1
    (json_a |> member "totals" |> member "unique_strains" |> to_int);
  let visible_projs =
    json_a |> member "by_project" |> to_list
    |> List.map (fun p -> p |> member "project_short_id" |> to_string)
  in
  Alcotest.(check (list string))
    "Only Project A is returned" [ proj_a_short ] visible_projs;

  (* 2. Explicit request for unassigned Project B returns 403 *)
  let* _ =
    Test_utils.assert_json_get ~handler:user_a_app
      ~path:
        (Printf.sprintf "/api/v1/analytics/strains-summary?project_id=%s"
           proj_b_short)
      ~expected_status:403 "User A cannot query unassigned Project B"
  in

  (* 3. Invalid category -> 400; Unknown project_id -> 404 *)
  let* _ =
    Test_utils.assert_json_get ~handler
      ~path:"/api/v1/analytics/strains-summary?category=InvalidCat"
      ~expected_status:400 "Invalid category returns 400"
  in
  let* _ =
    Test_utils.assert_json_get ~handler
      ~path:"/api/v1/analytics/strains-summary?project_id=DOES-NOT-EXIST-999999"
      ~expected_status:404 "Unknown project_id returns 404"
  in
  Lwt.return ()

let test_csv_export_format _switch () =
  let open Lwt.Syntax in
  let tag = unique_tag "AnlS8" in
  let* proj_id, proj_short = create_project (tag ^ " CSV Proj") in
  let* st_id =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_RM1") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* _ =
    create_sample ~project_id:proj_id ~category:"Source" ~strain_id:st_id ()
  in

  let* res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%d&format=csv" proj_id)
      ~expected_status:200 "GET strains-summary?format=csv returns 200"
  in
  let ct = Dream.header res "Content-Type" |> Option.value ~default:"" in
  Alcotest.(check bool)
    "Content-Type is text/csv" true
    (String.starts_with ~prefix:"text/csv" ct);
  let* body = Dream.body res in
  let lines = String.split_on_char '\n' (String.trim body) in
  Alcotest.(check string)
    "CSV header matches expected columns"
    "Organism Group,Domain,Species,Projects,Unique Strains,Source \
     Samples,Experimental Samples,Colonies Imaged"
    (List.hd lines);
  let expected_row =
    Printf.sprintf "Yeast,Fungi,Rhodotorula mucilaginosa,%s,1,1,0," proj_short
  in
  Alcotest.(check bool)
    ("CSV contains expected species row: " ^ expected_row)
    true
    (List.exists (fun l -> String.trim l = expected_row) lines);
  Lwt.return ()

let test_metadata_filtering_single_and_multi_value _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlMeta1" in
  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:"/api/v1/settings/project_metadata_template"
      ~body:
        {|{"value": [{"key": "Application", "field_type": ["Enum", ["Phenotyping", "NGS Library Prep"]]}]}|}
      ~expected_status:204 "Configure Application Enum metadata template"
  in
  let create_project_with_app name app =
    let* res =
      Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
        ~body:
          (Printf.sprintf
             {|{"name": %S, "status": "Active", "metadata": {"Application": %S}}|}
             name app)
        ~expected_status:201 ("Create project " ^ name)
    in
    let* body = Dream.body res in
    let j = Yojson.Safe.from_string body in
    Lwt.return (j |> member "id" |> to_int, j |> member "short_id" |> to_string)
  in
  let* proj_pheno_id, proj_pheno_short =
    create_project_with_app (tag ^ " Pheno") "Phenotyping"
  in
  let* proj_ngs_id, proj_ngs_short =
    create_project_with_app (tag ^ " NGS") "NGS Library Prep"
  in
  let* st_yeast =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_RM1") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* st_bact =
    create_strain ~genus:"Bradyrhizobium" ~species:"canariense"
      ~strain_name:(tag ^ "_BC1") ~domain:"Bacteria" ()
  in
  let* _ =
    create_sample ~project_id:proj_pheno_id ~category:"Source"
      ~strain_id:st_yeast ()
  in
  let* _ =
    create_sample ~project_id:proj_ngs_id ~category:"Source" ~strain_id:st_bact
      ()
  in
  let* _ =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/plates"
      ~body:
        (Printf.sprintf
           {|{"name": "%s Pheno Plate", "project_id": %d, "plate_format": "96-well"}|}
           tag proj_pheno_id)
      ~expected_status:201 "Create Phenotyping plate"
  in
  let* _ =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/plates"
      ~body:
        (Printf.sprintf
           {|{"name": "%s NGS Plate", "project_id": %d, "plate_format": "96-well"}|}
           tag proj_ngs_id)
      ~expected_status:201 "Create NGS plate"
  in

  (* 1. Filter by Application=phenotyping (case-insensitive) -> only Pheno project *)
  let* res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%s,%s&metadata_key=Application&metadata_value=phenotyping"
           proj_pheno_short proj_ngs_short)
      ~expected_status:200 "GET summary filtered by Application=phenotyping"
  in
  let* body = Dream.body res in
  let json = Yojson.Safe.from_string body in
  let t = json |> member "totals" in
  Alcotest.(check int)
    "Only 1 matching project" 1
    (t |> member "projects_count" |> to_int);
  Alcotest.(check int)
    "Only 1 strain from Phenotyping project" 1
    (t |> member "unique_strains" |> to_int);
  Alcotest.(check int)
    "Only 1 plate from Phenotyping project" 1
    (t |> member "plates_count" |> to_int);
  let proj_row = json |> member "by_project" |> to_list |> List.hd in
  Alcotest.(check string)
    "Returned project is Phenotyping project" proj_pheno_short
    (proj_row |> member "project_short_id" |> to_string);
  Alcotest.(check string)
    "by_project exposes project metadata" "Phenotyping"
    (proj_row |> member "metadata" |> member "Application" |> to_string);

  (* 2. Comma-separated multi-value filter matches both *)
  let* both_res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%s,%s&metadata_key=Application&metadata_value=Phenotyping,NGS%%20Library%%20Prep"
           proj_pheno_short proj_ngs_short)
      ~expected_status:200 "GET summary with multi-value metadata filter"
  in
  let* both_body = Dream.body both_res in
  let both_t = Yojson.Safe.from_string both_body |> member "totals" in
  Alcotest.(check int)
    "Multi-value metadata filter returns both projects" 2
    (both_t |> member "projects_count" |> to_int);
  Alcotest.(check int)
    "Multi-value metadata filter returns 2 unique strains" 2
    (both_t |> member "unique_strains" |> to_int);
  Lwt.return ()

let test_metadata_unset_validation_csv_and_rbac _switch () =
  let open Lwt.Syntax in
  let open Yojson.Safe.Util in
  let tag = unique_tag "AnlMeta2" in
  let* _ =
    Test_utils.assert_json_put ~handler
      ~path:"/api/v1/settings/project_metadata_template"
      ~body:
        {|{"value": [{"key": "Application", "field_type": ["Enum", ["Phenotyping", "NGS Library Prep"]]}]}|}
      ~expected_status:204 "Configure Application template"
  in
  let* proj_a_res =
    Test_utils.assert_json_post ~handler ~path:"/api/v1/projects"
      ~body:
        (Printf.sprintf
           {|{"name": "%s Pheno", "status": "Active", "metadata": {"Application": "Phenotyping"}}|}
           tag)
      ~expected_status:201 "Create Project A with Application=Phenotyping"
  in
  let* proj_a_body = Dream.body proj_a_res in
  let proj_a_json = Yojson.Safe.from_string proj_a_body in
  let proj_a_id = proj_a_json |> member "id" |> to_int in
  let proj_a_short = proj_a_json |> member "short_id" |> to_string in

  let* proj_b_id, proj_b_short = create_project (tag ^ " Unset Meta") in

  let* st_a =
    create_strain ~genus:"Rhodotorula" ~species:"mucilaginosa"
      ~strain_name:(tag ^ "_RM") ~domain:"Fungi" ~taxonomic_group:"Yeast" ()
  in
  let* st_b =
    create_strain ~genus:"Bradyrhizobium" ~species:"canariense"
      ~strain_name:(tag ^ "_BC") ~domain:"Bacteria" ()
  in
  let* _ =
    create_sample ~project_id:proj_a_id ~category:"Source" ~strain_id:st_a ()
  in
  let* _ =
    create_sample ~project_id:proj_b_id ~category:"Source" ~strain_id:st_b ()
  in

  (* 1. __unset__ returns only Project B *)
  let* unset_res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%s,%s&metadata_key=Application&metadata_value=__unset__"
           proj_a_short proj_b_short)
      ~expected_status:200 "GET summary with metadata_value=__unset__"
  in
  let* unset_body = Dream.body unset_res in
  let unset_json = Yojson.Safe.from_string unset_body in
  Alcotest.(check int)
    "__unset__ matches only 1 project" 1
    (unset_json |> member "totals" |> member "projects_count" |> to_int);
  Alcotest.(check string)
    "__unset__ matches Project B" proj_b_short
    (unset_json |> member "by_project" |> to_list |> List.hd
   |> member "project_short_id" |> to_string);

  (* 2. Partial metadata query params return 400 *)
  let* _ =
    Test_utils.assert_json_get ~handler
      ~path:"/api/v1/analytics/strains-summary?metadata_value=Phenotyping"
      ~expected_status:400 "metadata_value without metadata_key returns 400"
  in
  let* _ =
    Test_utils.assert_json_get ~handler
      ~path:"/api/v1/analytics/strains-summary?metadata_key=Application"
      ~expected_status:400 "metadata_key without metadata_value returns 400"
  in

  (* 3. CSV export respects metadata filter *)
  let* csv_res =
    Test_utils.assert_json_get ~handler
      ~path:
        (Printf.sprintf
           "/api/v1/analytics/strains-summary?project_id=%s,%s&metadata_key=Application&metadata_value=Phenotyping&format=csv"
           proj_a_short proj_b_short)
      ~expected_status:200 "CSV export with metadata filter"
  in
  let* csv_body = Dream.body csv_res in
  Alcotest.(check bool)
    "CSV includes Phenotyping species" true
    (Re.execp (Re.compile (Re.str "Rhodotorula mucilaginosa")) csv_body);
  Alcotest.(check bool)
    "CSV excludes unset-project species" false
    (Re.execp (Re.compile (Re.str "Bradyrhizobium canariense")) csv_body);

  (* 4. RBAC: user assigned ONLY to Project B sees 0 Phenotyping projects *)
  let* user_b_email, user_b_app =
    Test_utils.create_scoped_user ~prefix:"anl_meta_b" ~role_str:"project_user"
  in
  let* _ =
    Test_utils.assert_json_post ~handler
      ~path:(Printf.sprintf "/api/v1/projects/%s/users" proj_b_short)
      ~body:(Printf.sprintf {|{"email": %S}|} user_b_email)
      ~expected_status:204 "Assign user B to Project B"
  in
  let* rbac_res =
    Test_utils.assert_json_get ~handler:user_b_app
      ~path:
        "/api/v1/analytics/strains-summary?metadata_key=Application&metadata_value=Phenotyping"
      ~expected_status:200 "Scoped user queries Phenotyping projects"
  in
  let* rbac_body = Dream.body rbac_res in
  Alcotest.(check int)
    "Scoped user sees 0 unassigned Phenotyping projects" 0
    (Yojson.Safe.from_string rbac_body
    |> member "totals" |> member "projects_count" |> to_int);
  Lwt.return ()

let suite =
  [
    ( "Analytics API",
      [
        Alcotest_lwt.test_case
          "Single-project strain and species breakdown deduplicates tubes"
          `Quick test_single_project_strain_and_species_summary;
        Alcotest_lwt.test_case
          "Cross-project deduplication and shared strains accounting" `Quick
          test_cross_project_deduplication_and_shared_strains;
        Alcotest_lwt.test_case
          "Source vs Experimental scope and archived sample filtering" `Quick
          test_category_scope_and_archived_filtering;
        Alcotest_lwt.test_case
          "Domain rollup and classification coverage metrics" `Quick
          test_domain_rollup_and_classification_coverage;
        Alcotest_lwt.test_case
          "Plates and occupied wells exclude storage cryovials and archived \
           plates"
          `Quick test_plates_and_occupied_wells_exclude_cryovials;
        Alcotest_lwt.test_case
          "Canonical analysis_runs registered images and colonies imaged" `Quick
          test_canonical_analysis_runs_images_and_colonies_imaged;
        Alcotest_lwt.test_case
          "RBAC project scoping and query parameter validation" `Quick
          test_rbac_project_scoping_and_query_validation;
        Alcotest_lwt.test_case "CSV export format (?format=csv)" `Quick
          test_csv_export_format;
        Alcotest_lwt.test_case
          "Project metadata filtering (single and multi-value)" `Quick
          test_metadata_filtering_single_and_multi_value;
        Alcotest_lwt.test_case
          "Project metadata __unset__, validation, CSV, and RBAC" `Quick
          test_metadata_unset_validation_csv_and_rbac;
      ] );
  ]
