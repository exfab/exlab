(** PostgreSQL read-only aggregation queries for Strain & Phenotyping Analytics.
*)

open Exlab_core.Types

val get_strains_summary :
  ?user_id:int ->
  ?project_ids:int list ->
  ?category:sample_category ->
  ?include_archived:bool ->
  ?media_tool:string ->
  ?metadata_filter:string * string list ->
  unit ->
  (Exlab_core.Analytics.strains_summary, [> Caqti_error.t ]) result Lwt.t
(** Computes the deduplicated strain, species, project, plate, and canonical
    media summary for the requested project scope. *)
