(** PostgreSQL storage operations for hierarchical physical storage units
    ([Lab], [Freezer], [Shelf], [Rack], [Box]). *)

open Exlab_core.Types

val unit_t : storage_unit Caqti_type.t

val get_all_paths_map_tx :
  (module Caqti_lwt.CONNECTION) ->
  ( (int, storage_unit * storage_path_node list * string) Hashtbl.t,
    [> Caqti_error.t ] )
  result
  Lwt.t
(** Loads all storage units once within [Conn] and computes each unit's full
    ancestor path and formatted breadcrumb string in memory. *)

val get_descendant_ids_tx :
  (module Caqti_lwt.CONNECTION) ->
  int ->
  (int list, [> Caqti_error.t ]) result Lwt.t
(** Returns [unit_id] along with all of its descendant storage unit IDs. *)

val check_slot_available_tx :
  (module Caqti_lwt.CONNECTION) ->
  unit_id:int ->
  slot:string ->
  ?exclude_unit_id:int ->
  ?exclude_plate_id:int ->
  unit ->
  (unit, [> Caqti_error.t | `Conflict of string ]) result Lwt.t
(** Verifies that [slot] on [unit_id] is not already occupied by either a child
    storage unit or a stored plate/cryovial. *)

val find_tx :
  (module Caqti_lwt.CONNECTION) ->
  int ->
  (storage_unit option, [> Caqti_error.t ]) result Lwt.t

val get_path_tx :
  (module Caqti_lwt.CONNECTION) ->
  int ->
  (storage_path_node list, [> Caqti_error.t ]) result Lwt.t

val get_all : unit -> (storage_unit list, [> Caqti_error.t ]) result Lwt.t
val get_by_id : int -> (storage_unit option, [> Caqti_error.t ]) result Lwt.t

val get_by_uid :
  string -> (storage_unit option, [> Caqti_error.t ]) result Lwt.t

val get_by_short_id :
  string -> (storage_unit option, [> Caqti_error.t ]) result Lwt.t

val get_children :
  int option -> (storage_unit list, [> Caqti_error.t ]) result Lwt.t

val get_path : int -> (storage_path_node list, [> Caqti_error.t ]) result Lwt.t

val get_all_with_counts :
  unit ->
  ( (storage_unit * storage_path_node list * string * int * int) list,
    [> Caqti_error.t ] )
  result
  Lwt.t
(** Returns every storage unit with its ancestor path, formatted path string,
    direct child unit count, and directly stored plate/cryovial count. *)

val create :
  name:string ->
  unit_type:storage_unit_type ->
  ?parent_id:int ->
  ?parent_slot:string ->
  layout_kind:storage_layout_kind ->
  ?layout_rows:int ->
  ?layout_cols:int ->
  ?notes:string ->
  ?metadata:json ->
  unit ->
  ( storage_unit,
    [> Caqti_error.t
    | `Bad_Request of string
    | `Conflict of string
    | `Not_Found of string ] )
  result
  Lwt.t

val update :
  id:int ->
  name:string ->
  unit_type:storage_unit_type ->
  ?parent_id:int ->
  ?parent_slot:string ->
  layout_kind:storage_layout_kind ->
  ?layout_rows:int ->
  ?layout_cols:int ->
  ?notes:string ->
  ?metadata:json ->
  unit ->
  ( storage_unit,
    [> Caqti_error.t
    | `Bad_Request of string
    | `Conflict of string
    | `Not_Found of string ] )
  result
  Lwt.t

val delete :
  int ->
  (unit, [> Caqti_error.t | `Conflict of string | `Not_Found of string ]) result
  Lwt.t
