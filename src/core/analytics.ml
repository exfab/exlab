(** Pure domain types and aggregation logic for Strain & Phenotyping Analytics.
*)

open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Types

type project_row = {
  id : int;
  short_id : string;
  name : string;
  status : entity_status;
  metadata : json option;
}

type sample_strain_row = {
  project_id : int;
  sample_id : int;
  category : sample_category;
  sample_status : entity_status;
  strain_id : int option;
  community_id : int option;
  genus : string option;
  species : string option;
  domain : string option;
  taxonomic_group : string option;
}

type plate_row = {
  plate_id : int;
  plate_short_id : string;
  project_id : int;
  occupied_wells : int;
}

type plate_strain_well_row = {
  plate_short_id : string;
  project_id : int;
  strain_id : int;
  well_count : int;
}

type canonical_run_row = {
  project_id : int;
  tool_name : string;
  version_number : int;
  storage_base_uri : string;
  summary_metrics : json option;
  plate_media : json option;
}

type canonical_run_summary = {
  tool_name : string;
  version_number : int;
  storage_base_uri : string;
  images_count : int;
  plates_with_media : int;
  colonies_imaged : int option; [@yojson.option]
}
[@@deriving yojson, show, eq]

type species_entry = {
  species : string;
  domain : string;
  organism_group : string;
  unique_strains : int;
  source_samples : int;
  experimental_samples : int;
  colonies_imaged : int option; [@yojson.option]
  projects : string list;
}
[@@deriving yojson, show, eq]

type group_summary = {
  name : string;
  unique_strains : int;
  source_strains : int;
  experimental_strains : int;
  distinct_species : int;
  source_samples : int;
  experimental_samples : int;
  registered_images : int option; [@yojson.option]
  colonies_imaged : int option; [@yojson.option]
  projects : string list;
  species_breakdown : species_entry list;
}
[@@deriving yojson, show, eq]

type project_summary = {
  project_id : int;
  project_short_id : string;
  project_name : string;
  status : entity_status;
  metadata : json option; [@yojson.option]
  unique_strains : int;
  shared_strains : int;
  source_strains : int;
  experimental_strains : int;
  distinct_species : int;
  source_samples : int;
  experimental_samples : int;
  plates_count : int;
  occupied_wells_count : int;
  primary_media_tool : string option; [@yojson.option]
  registered_images : int option; [@yojson.option]
  colonies_imaged : int option; [@yojson.option]
  canonical_runs : canonical_run_summary list;
}
[@@deriving yojson, show, eq]

type totals_summary = {
  unique_strains : int;
  source_strains : int;
  experimental_strains : int;
  distinct_species : int;
  projects_count : int;
  source_samples : int;
  experimental_samples : int;
  plates_count : int;
  occupied_wells_count : int;
  registered_images : int option; [@yojson.option]
  colonies_imaged : int option; [@yojson.option]
  shared_strains_across_projects : int;
}
[@@deriving yojson, show, eq]

type coverage_summary = {
  total_catalog_strains : int;
  linked_strains : int;
  unlinked_catalog_strains : int;
  strains_missing_domain : int;
  strains_missing_species : int;
  samples_without_strain : int;
}
[@@deriving yojson, show, eq]

type strains_summary = {
  totals : totals_summary;
  by_organism_group : group_summary list;
  by_domain : group_summary list;
  by_project : project_summary list;
  coverage : coverage_summary;
}
[@@deriving yojson, show, eq]

let is_unknown_label s =
  match String.lowercase_ascii s with
  | "unknown" | "unassigned" | "n/a" | "na" -> true
  | _ -> false

let is_missing_domain ~domain =
  match String_utils.clean_option domain with
  | None -> true
  | Some d -> is_unknown_label d

let is_missing_species ~species =
  match String_utils.clean_option species with
  | None -> true
  | Some s -> is_unknown_label s

let format_species ~genus ~species =
  match
    (String_utils.clean_option genus, String_utils.clean_option species)
  with
  | Some g, Some s when is_unknown_label g && is_unknown_label s -> "Unassigned"
  | Some g, Some s -> g ^ " " ^ s
  | Some g, None when is_unknown_label g -> "Unassigned"
  | Some g, None -> g ^ " sp."
  | None, Some s when is_unknown_label s -> "Unassigned"
  | None, Some s -> s
  | None, None -> "Unassigned"

let effective_domain ~domain =
  Option.value ~default:"Unassigned" (String_utils.clean_option domain)

let effective_organism_group ~domain ~taxonomic_group =
  match String_utils.clean_option taxonomic_group with
  | Some tg -> tg
  | None -> effective_domain ~domain

let sorted_keys_naturally tbl =
  Hashtbl.fold (fun k () acc -> k :: acc) tbl []
  |> List.sort String_utils.natural_compare

let extract_plate_image_counts (plate_media : json option) : (string * int) list
    =
  match plate_media with
  | Some (`Assoc fields) ->
      List.filter_map
        (fun (plate_sid, v) ->
          match v with
          | `List pts when pts <> [] -> Some (plate_sid, List.length pts)
          | _ -> None)
        fields
  | _ -> []

let extract_metric_int (summary_metrics : json option) keys =
  match summary_metrics with
  | Some (`Assoc fields) ->
      List.find_map
        (fun key ->
          match List.assoc_opt key fields with
          | Some (`Int n) when n > 0 -> Some n
          | _ -> None)
        keys
  | _ -> None

let is_raw_imager_tool tool_name =
  let lower = String.lowercase_ascii (String.trim tool_name) in
  let has_sub sub =
    let s_len = String.length sub in
    let l_len = String.length lower in
    if s_len = 0 || s_len > l_len then false
    else
      let rec loop i =
        if i > l_len - s_len then false
        else if String.sub lower i s_len = sub then true
        else loop (i + 1)
      in
      loop 0
  in
  has_sub "imager" || has_sub "raw" || has_sub "canon"

let project_matches_metadata_filter ~key ~values (p : project_row) =
  let wanted =
    values
    |> List.filter_map (fun v ->
        Option.map String.lowercase_ascii (String_utils.non_empty v))
  in
  if wanted = [] then true
  else
    let current_val_opt =
      match p.metadata with
      | Some (`Assoc fields) -> (
          match List.assoc_opt key fields with
          | Some (`String s) -> String_utils.non_empty s
          | Some (`Int i) -> Some (string_of_int i)
          | Some (`Float f) -> Some (string_of_float f)
          | Some (`Bool b) -> Some (string_of_bool b)
          | _ -> None)
      | _ -> None
    in
    match current_val_opt with
    | None -> List.mem "__unset__" wanted
    | Some cur -> List.mem (String.lowercase_ascii cur) wanted

let compute_summary ~projects ~sample_rows ?(plates = [])
    ?(plate_strain_wells = []) ?(canonical_runs = [])
    ?(total_catalog_strains = 0) ?category ?(include_archived = false)
    ?media_tool ?metadata_filter () =
  let projects =
    match metadata_filter with
    | None -> projects
    | Some (key, values) ->
        List.filter (project_matches_metadata_filter ~key ~values) projects
  in
  let project_by_id = Hashtbl.create (List.length projects) in
  List.iter
    (fun (p : project_row) -> Hashtbl.replace project_by_id p.id p)
    projects;

  let active_rows =
    List.filter
      (fun (r : sample_strain_row) ->
        let cat_ok =
          match category with None -> true | Some c -> r.category = c
        in
        Hashtbl.mem project_by_id r.project_id
        && cat_ok
        && (include_archived || r.sample_status <> Archived))
      sample_rows
  in

  let all_strains = Hashtbl.create 64 in
  let all_source_strains = Hashtbl.create 64 in
  let all_exp_strains = Hashtbl.create 64 in
  let all_species = Hashtbl.create 64 in
  let strain_projects : (int, (int, unit) Hashtbl.t) Hashtbl.t =
    Hashtbl.create 64
  in
  let total_source_samples = ref 0 in
  let total_exp_samples = ref 0 in

  (* Per-project accumulators *)
  let proj_strains : (int, (int, unit) Hashtbl.t) Hashtbl.t =
    Hashtbl.create 16
  in
  let proj_source_strains : (int, (int, unit) Hashtbl.t) Hashtbl.t =
    Hashtbl.create 16
  in
  let proj_exp_strains : (int, (int, unit) Hashtbl.t) Hashtbl.t =
    Hashtbl.create 16
  in
  let proj_species : (int, (string, unit) Hashtbl.t) Hashtbl.t =
    Hashtbl.create 16
  in
  let proj_source_samples : (int, int ref) Hashtbl.t = Hashtbl.create 16 in
  let proj_exp_samples : (int, int ref) Hashtbl.t = Hashtbl.create 16 in

  let get_set tbl key =
    match Hashtbl.find_opt tbl key with
    | Some s -> s
    | None ->
        let s = Hashtbl.create 16 in
        Hashtbl.replace tbl key s;
        s
  in
  let incr_map tbl key =
    match Hashtbl.find_opt tbl key with
    | Some r -> incr r
    | None -> Hashtbl.replace tbl key (ref 1)
  in
  let add_map tbl key delta =
    match Hashtbl.find_opt tbl key with
    | Some r -> r := !r + delta
    | None -> Hashtbl.replace tbl key (ref delta)
  in
  let get_int tbl key =
    match Hashtbl.find_opt tbl key with Some r -> !r | None -> 0
  in

  (* Plate & occupied-well indexes (plates only; cryovials excluded) *)
  let proj_plates : (int, int ref) Hashtbl.t = Hashtbl.create 16 in
  let proj_wells : (int, int ref) Hashtbl.t = Hashtbl.create 16 in
  let plate_wells_by_key : (int * string, int) Hashtbl.t = Hashtbl.create 64 in
  let total_plates = ref 0 in
  let total_wells = ref 0 in
  List.iter
    (fun (p : plate_row) ->
      if Hashtbl.mem project_by_id p.project_id then (
        Hashtbl.replace plate_wells_by_key
          (p.project_id, String.uppercase_ascii p.plate_short_id)
          p.occupied_wells;
        incr total_plates;
        add_map proj_plates p.project_id 1;
        total_wells := !total_wells + p.occupied_wells;
        add_map proj_wells p.project_id p.occupied_wells))
    plates;

  (* Index plate -> (strain_id * well_count) for per-strain colonies_imaged *)
  let plate_strains_by_key : (int * string, (int * int) list ref) Hashtbl.t =
    Hashtbl.create 64
  in
  List.iter
    (fun (psw : plate_strain_well_row) ->
      if Hashtbl.mem project_by_id psw.project_id then
        let k = (psw.project_id, String.uppercase_ascii psw.plate_short_id) in
        match Hashtbl.find_opt plate_strains_by_key k with
        | Some r -> r := (psw.strain_id, psw.well_count) :: !r
        | None ->
            Hashtbl.replace plate_strains_by_key k
              (ref [ (psw.strain_id, psw.well_count) ]))
    plate_strain_wells;

  (* Evaluate canonical analysis_runs per project without double-counting across tools *)
  let runs_by_proj :
      (int, (canonical_run_summary * (string * int) list) list ref) Hashtbl.t =
    Hashtbl.create 16
  in
  List.iter
    (fun (run : canonical_run_row) ->
      if Hashtbl.mem project_by_id run.project_id then
        let plate_counts = extract_plate_image_counts run.plate_media in
        let plates_with_media = List.length plate_counts in
        let images_from_media =
          List.fold_left (fun acc (_, n) -> acc + n) 0 plate_counts
        in
        let images_count =
          if images_from_media > 0 then images_from_media
          else
            Option.value ~default:0
              (extract_metric_int run.summary_metrics
                 [ "media_files_count"; "images_count" ])
        in
        let colonies_from_plates =
          List.fold_left
            (fun acc (plate_sid, n_imgs) ->
              let w =
                Option.value ~default:0
                  (Hashtbl.find_opt plate_wells_by_key
                     (run.project_id, String.uppercase_ascii plate_sid))
              in
              acc + (n_imgs * w))
            0 plate_counts
        in
        let colonies_imaged =
          if colonies_from_plates > 0 then Some colonies_from_plates
          else
            extract_metric_int run.summary_metrics
              [ "colonies_imaged"; "total_colonies_imaged" ]
        in
        let summary : canonical_run_summary =
          {
            tool_name = run.tool_name;
            version_number = run.version_number;
            storage_base_uri = run.storage_base_uri;
            images_count;
            plates_with_media;
            colonies_imaged;
          }
        in
        match Hashtbl.find_opt runs_by_proj run.project_id with
        | Some r -> r := (summary, plate_counts) :: !r
        | None ->
            Hashtbl.replace runs_by_proj run.project_id
              (ref [ (summary, plate_counts) ]))
    canonical_runs;

  let select_primary_run
      (entries : (canonical_run_summary * (string * int) list) list) =
    let with_media = List.filter (fun (s, _) -> s.images_count > 0) entries in
    match String_utils.clean_option media_tool with
    | Some wanted ->
        let lw = String.lowercase_ascii wanted in
        List.find_opt
          (fun (s, _) -> String.lowercase_ascii (String.trim s.tool_name) = lw)
          with_media
    | None -> (
        let ranked =
          List.sort
            (fun (a, _) (b, _) ->
              let raw_cmp =
                Bool.compare
                  (is_raw_imager_tool b.tool_name)
                  (is_raw_imager_tool a.tool_name)
              in
              if raw_cmp <> 0 then raw_cmp
              else
                let pm_cmp =
                  Bool.compare (b.plates_with_media > 0)
                    (a.plates_with_media > 0)
                in
                if pm_cmp <> 0 then pm_cmp
                else
                  let img_cmp = Int.compare b.images_count a.images_count in
                  if img_cmp <> 0 then img_cmp
                  else String_utils.natural_compare a.tool_name b.tool_name)
            with_media
        in
        match ranked with x :: _ -> Some x | [] -> None)
  in

  let proj_primary_run : (int, canonical_run_summary) Hashtbl.t =
    Hashtbl.create 16
  in
  let strain_colonies_imaged : (int, int ref) Hashtbl.t = Hashtbl.create 64 in
  let strain_imaged_plates : (int, (int * string * int) list ref) Hashtbl.t =
    Hashtbl.create 64
  in
  let total_images_sum = ref 0 in
  let total_images_any = ref false in
  let total_colonies_sum = ref 0 in
  let total_colonies_any = ref false in

  Hashtbl.iter
    (fun pid entries_ref ->
      match select_primary_run !entries_ref with
      | None -> ()
      | Some (primary, plate_counts) ->
          Hashtbl.replace proj_primary_run pid primary;
          total_images_any := true;
          total_images_sum := !total_images_sum + primary.images_count;
          (match primary.colonies_imaged with
          | Some c ->
              total_colonies_any := true;
              total_colonies_sum := !total_colonies_sum + c
          | None -> ());
          List.iter
            (fun (plate_sid, n_imgs) ->
              let upper_sid = String.uppercase_ascii plate_sid in
              match Hashtbl.find_opt plate_strains_by_key (pid, upper_sid) with
              | None -> ()
              | Some sw_ref ->
                  List.iter
                    (fun (sid, w_cnt) ->
                      add_map strain_colonies_imaged sid (n_imgs * w_cnt);
                      match Hashtbl.find_opt strain_imaged_plates sid with
                      | Some r -> r := (pid, upper_sid, n_imgs) :: !r
                      | None ->
                          Hashtbl.replace strain_imaged_plates sid
                            (ref [ (pid, upper_sid, n_imgs) ]))
                    !sw_ref)
            plate_counts)
    runs_by_proj;

  let build_groups ~key_of_row =
    let grp_strains : (string, (int, unit) Hashtbl.t) Hashtbl.t =
      Hashtbl.create 16
    in
    let grp_src_strains : (string, (int, unit) Hashtbl.t) Hashtbl.t =
      Hashtbl.create 16
    in
    let grp_exp_strains : (string, (int, unit) Hashtbl.t) Hashtbl.t =
      Hashtbl.create 16
    in
    let grp_species_set : (string, (string, unit) Hashtbl.t) Hashtbl.t =
      Hashtbl.create 16
    in
    let grp_projects : (string, (string, unit) Hashtbl.t) Hashtbl.t =
      Hashtbl.create 16
    in
    let grp_src_samples : (string, int ref) Hashtbl.t = Hashtbl.create 16 in
    let grp_exp_samples : (string, int ref) Hashtbl.t = Hashtbl.create 16 in
    let sp_strains : (string * string, (int, unit) Hashtbl.t) Hashtbl.t =
      Hashtbl.create 64
    in
    let sp_projects : (string * string, (string, unit) Hashtbl.t) Hashtbl.t =
      Hashtbl.create 64
    in
    let sp_meta : (string * string, string * string) Hashtbl.t =
      Hashtbl.create 64
    in
    let sp_src_samples : (string * string, int ref) Hashtbl.t =
      Hashtbl.create 64
    in
    let sp_exp_samples : (string * string, int ref) Hashtbl.t =
      Hashtbl.create 64
    in
    List.iter
      (fun (r : sample_strain_row) ->
        match (r.strain_id, Hashtbl.find_opt project_by_id r.project_id) with
        | Some sid, Some proj -> (
            let dom = effective_domain ~domain:r.domain in
            let org_grp =
              effective_organism_group ~domain:r.domain
                ~taxonomic_group:r.taxonomic_group
            in
            let grp = key_of_row r in
            let sp = format_species ~genus:r.genus ~species:r.species in
            Hashtbl.replace (get_set grp_strains grp) sid ();
            Hashtbl.replace (get_set grp_species_set grp) sp ();
            Hashtbl.replace (get_set grp_projects grp) proj.short_id ();
            let sp_key = (grp, sp) in
            Hashtbl.replace (get_set sp_strains sp_key) sid ();
            Hashtbl.replace (get_set sp_projects sp_key) proj.short_id ();
            Hashtbl.replace sp_meta sp_key (dom, org_grp);
            match r.category with
            | Source ->
                Hashtbl.replace (get_set grp_src_strains grp) sid ();
                incr_map grp_src_samples grp;
                incr_map sp_src_samples sp_key
            | Experimental ->
                Hashtbl.replace (get_set grp_exp_strains grp) sid ();
                incr_map grp_exp_samples grp;
                incr_map sp_exp_samples sp_key)
        | _ -> ())
      active_rows;
    let sum_colonies_for_strain_set tbl =
      let total = ref 0 in
      let any = ref false in
      Hashtbl.iter
        (fun sid () ->
          match Hashtbl.find_opt strain_colonies_imaged sid with
          | Some r ->
              any := true;
              total := !total + !r
          | None -> ())
        tbl;
      if !any then Some !total else None
    in
    let sum_images_for_strain_set tbl =
      let plates_seen : (int * string, int) Hashtbl.t = Hashtbl.create 16 in
      Hashtbl.iter
        (fun sid () ->
          match Hashtbl.find_opt strain_imaged_plates sid with
          | Some r ->
              List.iter
                (fun (pid, psid, n_imgs) ->
                  Hashtbl.replace plates_seen (pid, psid) n_imgs)
                !r
          | None -> ())
        tbl;
      if Hashtbl.length plates_seen = 0 then None
      else Some (Hashtbl.fold (fun _ n acc -> acc + n) plates_seen 0)
    in
    Hashtbl.fold
      (fun grp_name strain_tbl acc ->
        let sp_set = get_set grp_species_set grp_name in
        let species_breakdown =
          Hashtbl.fold
            (fun sp_name () sp_acc ->
              let key = (grp_name, sp_name) in
              let dom, org_grp =
                Option.value ~default:("Unassigned", grp_name)
                  (Hashtbl.find_opt sp_meta key)
              in
              let sp_strain_set = get_set sp_strains key in
              let entry =
                {
                  species = sp_name;
                  domain = dom;
                  organism_group = org_grp;
                  unique_strains = Hashtbl.length sp_strain_set;
                  source_samples = get_int sp_src_samples key;
                  experimental_samples = get_int sp_exp_samples key;
                  colonies_imaged = sum_colonies_for_strain_set sp_strain_set;
                  projects = sorted_keys_naturally (get_set sp_projects key);
                }
              in
              entry :: sp_acc)
            sp_set []
          |> List.sort (fun (a : species_entry) (b : species_entry) ->
              let c = Int.compare b.unique_strains a.unique_strains in
              if c <> 0 then c
              else String_utils.natural_compare a.species b.species)
        in
        let g =
          {
            name = grp_name;
            unique_strains = Hashtbl.length strain_tbl;
            source_strains = Hashtbl.length (get_set grp_src_strains grp_name);
            experimental_strains =
              Hashtbl.length (get_set grp_exp_strains grp_name);
            distinct_species = Hashtbl.length sp_set;
            source_samples = get_int grp_src_samples grp_name;
            experimental_samples = get_int grp_exp_samples grp_name;
            registered_images = sum_images_for_strain_set strain_tbl;
            colonies_imaged = sum_colonies_for_strain_set strain_tbl;
            projects = sorted_keys_naturally (get_set grp_projects grp_name);
            species_breakdown;
          }
        in
        g :: acc)
      grp_strains []
    |> List.sort (fun (a : group_summary) (b : group_summary) ->
        let c = Int.compare b.unique_strains a.unique_strains in
        if c <> 0 then c else String_utils.natural_compare a.name b.name)
  in

  let strains_missing_domain_set = Hashtbl.create 16 in
  let strains_missing_species_set = Hashtbl.create 16 in
  let samples_without_strain = ref 0 in

  List.iter
    (fun (r : sample_strain_row) ->
      (match r.category with
      | Source ->
          incr total_source_samples;
          incr_map proj_source_samples r.project_id
      | Experimental ->
          incr total_exp_samples;
          incr_map proj_exp_samples r.project_id);
      match (r.strain_id, Hashtbl.find_opt project_by_id r.project_id) with
      | Some sid, Some proj -> (
          let sp = format_species ~genus:r.genus ~species:r.species in
          Hashtbl.replace all_strains sid ();
          Hashtbl.replace all_species sp ();
          Hashtbl.replace (get_set strain_projects sid) proj.id ();
          Hashtbl.replace (get_set proj_strains proj.id) sid ();
          Hashtbl.replace (get_set proj_species proj.id) sp ();
          if is_missing_domain ~domain:r.domain then
            Hashtbl.replace strains_missing_domain_set sid ();
          if is_missing_species ~species:r.species then
            Hashtbl.replace strains_missing_species_set sid ();
          match r.category with
          | Source ->
              Hashtbl.replace all_source_strains sid ();
              Hashtbl.replace (get_set proj_source_strains proj.id) sid ()
          | Experimental ->
              Hashtbl.replace all_exp_strains sid ();
              Hashtbl.replace (get_set proj_exp_strains proj.id) sid ())
      | None, Some _ ->
          if Option.is_none r.community_id then incr samples_without_strain
      | _ -> ())
    active_rows;

  let by_organism_group =
    build_groups ~key_of_row:(fun r ->
        effective_organism_group ~domain:r.domain
          ~taxonomic_group:r.taxonomic_group)
  in
  let by_domain =
    build_groups ~key_of_row:(fun r -> effective_domain ~domain:r.domain)
  in

  let shared_strain_set = Hashtbl.create 32 in
  Hashtbl.iter
    (fun sid pset ->
      if Hashtbl.length pset > 1 then Hashtbl.replace shared_strain_set sid ())
    strain_projects;

  let by_project =
    projects
    |> List.map (fun (p : project_row) ->
        let p_strains = get_set proj_strains p.id in
        let shared =
          Hashtbl.fold
            (fun sid () acc ->
              if Hashtbl.mem shared_strain_set sid then acc + 1 else acc)
            p_strains 0
        in
        let p_runs =
          match Hashtbl.find_opt runs_by_proj p.id with
          | None -> []
          | Some r ->
              !r |> List.map fst
              |> List.sort
                   (fun
                     (a : canonical_run_summary) (b : canonical_run_summary) ->
                     String_utils.natural_compare a.tool_name b.tool_name)
        in
        let primary_opt = Hashtbl.find_opt proj_primary_run p.id in
        {
          project_id = p.id;
          project_short_id = p.short_id;
          project_name = p.name;
          status = p.status;
          metadata = p.metadata;
          unique_strains = Hashtbl.length p_strains;
          shared_strains = shared;
          source_strains = Hashtbl.length (get_set proj_source_strains p.id);
          experimental_strains = Hashtbl.length (get_set proj_exp_strains p.id);
          distinct_species = Hashtbl.length (get_set proj_species p.id);
          source_samples = get_int proj_source_samples p.id;
          experimental_samples = get_int proj_exp_samples p.id;
          plates_count = get_int proj_plates p.id;
          occupied_wells_count = get_int proj_wells p.id;
          primary_media_tool =
            Option.map
              (fun (r : canonical_run_summary) -> r.tool_name)
              primary_opt;
          registered_images =
            Option.map
              (fun (r : canonical_run_summary) -> r.images_count)
              primary_opt;
          colonies_imaged =
            Option.bind primary_opt (fun (r : canonical_run_summary) ->
                r.colonies_imaged);
          canonical_runs = p_runs;
        })
    |> List.sort (fun (a : project_summary) (b : project_summary) ->
        String_utils.natural_compare a.project_short_id b.project_short_id)
  in

  let linked = Hashtbl.length all_strains in
  {
    totals =
      {
        unique_strains = linked;
        source_strains = Hashtbl.length all_source_strains;
        experimental_strains = Hashtbl.length all_exp_strains;
        distinct_species = Hashtbl.length all_species;
        projects_count = List.length projects;
        source_samples = !total_source_samples;
        experimental_samples = !total_exp_samples;
        plates_count = !total_plates;
        occupied_wells_count = !total_wells;
        registered_images =
          (if !total_images_any then Some !total_images_sum else None);
        colonies_imaged =
          (if !total_colonies_any then Some !total_colonies_sum else None);
        shared_strains_across_projects = Hashtbl.length shared_strain_set;
      };
    by_organism_group;
    by_domain;
    by_project;
    coverage =
      {
        total_catalog_strains;
        linked_strains = linked;
        unlinked_catalog_strains = max 0 (total_catalog_strains - linked);
        strains_missing_domain = Hashtbl.length strains_missing_domain_set;
        strains_missing_species = Hashtbl.length strains_missing_species_set;
        samples_without_strain = !samples_without_strain;
      };
  }

let summary_to_csv (summary : strains_summary) : string =
  let buf = Buffer.create 1024 in
  Buffer.add_string buf
    "Organism Group,Domain,Species,Projects,Unique Strains,Source \
     Samples,Experimental Samples,Colonies Imaged\n";
  List.iter
    (fun (grp : group_summary) ->
      List.iter
        (fun (sp : species_entry) ->
          let projects_str = String.concat "; " sp.projects in
          let colonies_str =
            match sp.colonies_imaged with
            | Some n -> string_of_int n
            | None -> ""
          in
          Printf.bprintf buf "%s,%s,%s,%s,%d,%d,%d,%s\n"
            (Export_data.escape_csv_field sp.organism_group)
            (Export_data.escape_csv_field sp.domain)
            (Export_data.escape_csv_field sp.species)
            (Export_data.escape_csv_field projects_str)
            sp.unique_strains sp.source_samples sp.experimental_samples
            colonies_str)
        grp.species_breakdown)
    summary.by_organism_group;
  Buffer.contents buf
