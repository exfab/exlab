(** Pure domain logic for physical storage units, layouts, hierarchy rules, and
    slot normalization. *)

open Types

val generate_short_id : seq:int -> string
(** [generate_short_id ~seq] formats a 1-based sequence number as ["LOC-0001"].
*)

val unit_type_rank : storage_unit_type -> int
(** [unit_type_rank t] returns the nesting rank of [t] ([Lab=0], [Freezer=1],
    [Shelf=2], [Rack=3], [Box=4]). *)

val validate_unit_name : string -> (string, string) result
(** [validate_unit_name name] trims [name] and rejects blank names. *)

val validate_hierarchy :
  parent_type:storage_unit_type option ->
  child_type:storage_unit_type ->
  (unit, string) result
(** [validate_hierarchy ~parent_type ~child_type] enforces that [Lab] is always
    root-level and any nested child has strictly greater {!unit_type_rank} than
    its parent (allowing intermediate levels like [Rack] or [Shelf] to be
    skipped). *)

val can_hold_containers : storage_unit_type -> bool
(** [can_hold_containers unit_type] returns [false] for organizational [Lab]
    folders and [true] for physical storage units ([Freezer], [Shelf], [Rack],
    [Box]). *)

val validate_layout :
  layout_kind:storage_layout_kind ->
  layout_rows:int option ->
  layout_cols:int option ->
  (int option * int option, string) result
(** [validate_layout ~layout_kind ~layout_rows ~layout_cols] validates and
    normalizes unit dimensions:
    - [Unslotted] -> [(None, None)]
    - [Grid] -> [rows] in [1..26], [cols] in [1..99]
    - [Stack] -> [rows] in [1..200], [cols = None] *)

val normalize_slot :
  unit:storage_unit -> string option -> (string option, string) result
(** [normalize_slot ~unit slot_opt] validates and canonicalizes a slot string
    against [unit]'s layout:
    - [Grid]: requires a slot; accepts alphanumeric (["b04"] -> ["B4"]) or
      row-major 1-based numeric index (["10"] in 9x9 -> ["B1"]).
    - [Stack]: requires a slot; accepts ["3"], ["03"], or ["Slot 3"] -> ["3"].
    - [Unslotted]: accepts [None] or an optional trimmed label. *)

val format_path : storage_path_node list -> string
(** [format_path nodes] renders a human-readable breadcrumb
    (["Lab › Freezer › Shelf › Box"]). *)

val format_short_path : storage_path_node list -> string
(** [format_short_path nodes] renders a compact short-ID path
    (["LOC-0001 / LOC-0002 / LOC-0004"]). *)

val default_templates : storage_unit_template list
(** Starter storage unit templates seeded into
    [system_settings['storage_unit_templates']]. *)
