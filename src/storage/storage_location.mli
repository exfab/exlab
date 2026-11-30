(** PostgreSQL storage operations for physical container placements
    ([storage_locations]) and sample/strain freezer location lookups. *)

open Exlab_core.Types

type placed_plate = {
  location : storage_location;
  plate : plate;
  unit : storage_unit;
  path : storage_path_node list;
  path_string : string;
  sample_count : int;
}
(** A stored plate or cryovial along with its resolved unit hierarchy and
    assigned sample count. *)

val upsert_for_plate :
  plate_id:int ->
  storage_unit_id:int ->
  ?slot:string ->
  ?notes:string ->
  ?metadata:json ->
  unit ->
  ( storage_location * storage_unit * storage_path_node list * string,
    [> Caqti_error.t
    | `Bad_Request of string
    | `Conflict of string
    | `Not_Found of string ] )
  result
  Lwt.t
(** Atomically places or moves a plate/cryovial into [storage_unit_id] (at
    optional [slot]), validating layout bounds and rejecting occupied slots with
    [`Conflict]. *)

val delete_by_plate_id : int -> (unit, [> Caqti_error.t ]) result Lwt.t
(** Removes a plate/cryovial from physical storage (idempotent). *)

val get_by_plate_id :
  int ->
  ( (storage_location * storage_unit * storage_path_node list * string) option,
    [> Caqti_error.t ] )
  result
  Lwt.t

val get_by_unit_id : int -> (placed_plate list, [> Caqti_error.t ]) result Lwt.t
(** Returns all containers stored directly inside [unit_id], ordered naturally
    by slot then plate short ID. *)

val get_by_sample_id :
  int -> (sample_storage_entry list, [> Caqti_error.t ]) result Lwt.t

val get_by_strain_id :
  ?user_id:int ->
  int ->
  (sample_storage_entry list, [> Caqti_error.t ]) result Lwt.t

val get_by_project_samples :
  int -> (sample_storage_entry list, [> Caqti_error.t ]) result Lwt.t
(** Returns all physical freezer location entries for active samples belonging
    to [project_id], powering the Storage column in project sample tables. *)

val get_all_filtered :
  ?user_id:int ->
  ?root_unit_id:int ->
  ?project_id:int ->
  ?container_type:container_type ->
  ?search:string ->
  unit ->
  (placed_plate list, [> Caqti_error.t ]) result Lwt.t
(** Lists stored plates/cryovials matching optional subtree, project,
    container_type, user access scope, and search filters. *)

val create_cryovial_and_store :
  sample:sample ->
  name:string ->
  ?storage_unit_id:int ->
  ?slot:string ->
  ?notes:string ->
  unit ->
  ( plate
    * (storage_location * storage_unit * storage_path_node list * string) option,
    [> Caqti_error.t
    | `Bad_Request of string
    | `Conflict of string
    | `Msg of string
    | `Not_Found of string ] )
  result
  Lwt.t
(** Atomically creates a [1-well] [Cryovial] container, assigns [sample] to well
    [A1], and optionally places it in [storage_unit_id] / [slot] inside one
    transaction (rolling back completely on slot conflict). *)
