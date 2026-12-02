open Alcotest
open Exlab_core.Types
open Exlab_core.Analytics

let make_project ?metadata id short_id name : project_row =
  { id; short_id; name; status = Active; metadata }

let make_sample ~project_id ~sample_id ~category ?strain_id ?genus ?species
    ?domain ?taxonomic_group ?(sample_status = Active) () : sample_strain_row =
  {
    project_id;
    sample_id;
    category;
    sample_status;
    strain_id;
    community_id = None;
    genus;
    species;
    domain;
    taxonomic_group;
  }

let test_empty_dataset () =
  let res = compute_summary ~projects:[] ~sample_rows:[] () in
  check int "unique_strains = 0" 0 res.totals.unique_strains;
  check int "projects_count = 0" 0 res.totals.projects_count;
  check (option int) "registered_images = None" None
    res.totals.registered_images;
  check (list string) "by_organism_group empty" []
    (List.map (fun g -> g.name) res.by_organism_group)

let test_species_formatting_and_metrics_fallback () =
  let p = make_project 1 "PROJ-001" "Soil Isolates" in
  let sample_rows =
    [
      make_sample ~project_id:1 ~sample_id:1 ~category:Source ~strain_id:10
        ~genus:"Rhodotorula" ~species:"" ~domain:"Fungi"
        ~taxonomic_group:"Yeast" ();
      make_sample ~project_id:1 ~sample_id:2 ~category:Source ~strain_id:11
        ~genus:"Unassigned" ~species:"Unassigned" ~domain:"Unassigned" ();
      make_sample ~project_id:1 ~sample_id:3 ~category:Experimental
        ~strain_id:12 ~genus:"Bradyrhizobium" ~species:"novel I, clade A"
        ~domain:"Bacteria" ();
    ]
  in
  let canonical_runs : canonical_run_row list =
    [
      {
        project_id = 1;
        tool_name = "S&P Imager";
        version_number = 1;
        storage_base_uri = "gs://lab-data/proj_001/EXPERIMENT";
        summary_metrics =
          Some
            (`Assoc
               [
                 ("media_files_count", `Int 6657);
                 ("colonies_imaged", `Int 359478);
               ]);
        plate_media = None;
      };
    ]
  in
  let res =
    compute_summary ~projects:[ p ] ~sample_rows ~canonical_runs
      ~total_catalog_strains:5 ()
  in
  check (option int) "Falls back to summary_metrics media_files_count"
    (Some 6657) res.totals.registered_images;
  check (option int) "Falls back to summary_metrics colonies_imaged"
    (Some 359478) res.totals.colonies_imaged;
  check int "unlinked_catalog_strains = 2" 2
    res.coverage.unlinked_catalog_strains;
  check int "strains_missing_species = 2 (blank + Unassigned)" 2
    res.coverage.strains_missing_species;
  let all_species =
    res.by_organism_group
    |> List.concat_map (fun g ->
        List.map (fun s -> s.species) g.species_breakdown)
  in
  check bool "Genus-only formats as 'Rhodotorula sp.'" true
    (List.mem "Rhodotorula sp." all_species);
  check bool "Unassigned/Unassigned collapses to 'Unassigned'" true
    (List.mem "Unassigned" all_species);
  let csv = summary_to_csv res in
  check bool "CSV escapes commas in species name" true
    (Re.execp (Re.compile (Re.str {|"Bradyrhizobium novel I, clade A"|})) csv)

let test_metadata_filter_in_core () =
  let p1 =
    make_project
      ~metadata:(`Assoc [ ("Application", `String "Phenotyping") ])
      1 "PROJ-001" "Pheno"
  in
  let p2 =
    make_project
      ~metadata:(`Assoc [ ("Application", `String "NGS Library Prep") ])
      2 "PROJ-002" "NGS"
  in
  let p3 = make_project 3 "PROJ-003" "Unset" in
  let sample_rows =
    [
      make_sample ~project_id:1 ~sample_id:1 ~category:Source ~strain_id:10
        ~genus:"Rhodotorula" ~species:"mucilaginosa" ~domain:"Fungi"
        ~taxonomic_group:"Yeast" ();
      make_sample ~project_id:2 ~sample_id:2 ~category:Source ~strain_id:11
        ~genus:"Bradyrhizobium" ~species:"canariense" ~domain:"Bacteria" ();
      make_sample ~project_id:3 ~sample_id:3 ~category:Source ~strain_id:12
        ~genus:"Neurospora" ~species:"crassa" ~domain:"Fungi"
        ~taxonomic_group:"Filamentous Fungi" ();
    ]
  in
  let res =
    compute_summary ~projects:[ p1; p2; p3 ] ~sample_rows
      ~metadata_filter:("Application", [ "phenotyping"; "__unset__" ])
      ()
  in
  check int "Matches Phenotyping + __unset__ (2 projects)" 2
    res.totals.projects_count;
  check int "Matches 2 unique strains" 2 res.totals.unique_strains

let suite =
  [
    ( "Analytics Core",
      [
        test_case "Empty dataset returns zero totals and null media" `Quick
          test_empty_dataset;
        test_case
          "Species formatting, summary_metrics fallback, and CSV escaping"
          `Quick test_species_formatting_and_metrics_fallback;
        test_case "Project metadata filtering with __unset__" `Quick
          test_metadata_filter_in_core;
      ] );
  ]
