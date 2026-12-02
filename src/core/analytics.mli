(** Pure domain types and aggregation logic for Strain & Phenotyping Analytics.
*)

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

val project_matches_metadata_filter :
  key:string -> values:string list -> project_row -> bool
(** Returns [true] when [project]'s [metadata] matches any of [values]
    (case-insensitively) for [key], or matches unset/blank when ["__unset__"] is
    among [values]. *)

val compute_summary :
  projects:project_row list ->
  sample_rows:sample_strain_row list ->
  ?plates:plate_row list ->
  ?plate_strain_wells:plate_strain_well_row list ->
  ?canonical_runs:canonical_run_row list ->
  ?total_catalog_strains:int ->
  ?category:sample_category ->
  ?include_archived:bool ->
  ?media_tool:string ->
  ?metadata_filter:string * string list ->
  unit ->
  strains_summary
(** Aggregates deduplicated strain, species, project, plate, and canonical media
    metrics across the supplied dataset. *)

val summary_to_csv : strains_summary -> string
(** Formats the species breakdown of a {!strains_summary} as RFC 4180 CSV. *)
