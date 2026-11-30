(** Pure domain logic for physical storage units, layouts, hierarchy rules, and
    slot normalization. *)

open Types

let generate_short_id ~seq = Printf.sprintf "LOC-%04d" seq

let unit_type_rank = function
  | Lab -> 0
  | Freezer -> 1
  | Shelf -> 2
  | Rack -> 3
  | Box -> 4

let validate_unit_name name =
  match String_utils.non_empty name with
  | None -> Error "Storage unit name cannot be empty"
  | Some clean -> Ok clean

let validate_hierarchy ~parent_type ~child_type =
  match (parent_type, child_type) with
  | Some _, Lab -> Error "A Lab must be a top-level storage unit."
  | None, _ -> Ok ()
  | Some pt, ct ->
      if unit_type_rank pt < unit_type_rank ct then Ok ()
      else
        Error
          (Printf.sprintf "Cannot place a %s inside a %s."
             (string_of_storage_unit_type ct)
             (string_of_storage_unit_type pt))

let can_hold_containers = function
  | Lab -> false
  | Freezer | Shelf | Rack | Box -> true

let validate_layout ~layout_kind ~layout_rows ~layout_cols =
  match layout_kind with
  | Unslotted -> Ok (None, None)
  | Grid -> (
      match (layout_rows, layout_cols) with
      | Some r, Some c when r >= 1 && r <= 26 && c >= 1 && c <= 99 ->
          Ok (Some r, Some c)
      | _ ->
          Error
            "Grid layout requires layout_rows (1-26) and layout_cols (1-99).")
  | Stack -> (
      match layout_rows with
      | Some r when r >= 1 && r <= 200 -> Ok (Some r, None)
      | _ -> Error "Stack layout requires layout_rows (1-200).")

let format_grid_coordinate ~row ~col =
  let row_char = char_of_int (int_of_char 'A' + row) in
  Printf.sprintf "%c%d" row_char (col + 1)

let strip_slot_prefix s =
  let lower = String.lowercase_ascii s in
  if String.starts_with ~prefix:"slot " lower then
    String.sub s 5 (String.length s - 5) |> String.trim
  else if String.starts_with ~prefix:"slot" lower then
    String.sub s 4 (String.length s - 4) |> String.trim
  else s

let normalize_slot ~(unit : storage_unit) slot_opt =
  match unit.layout_kind with
  | Unslotted -> Ok (String_utils.clean_option slot_opt)
  | Grid -> (
      let rows = Option.value ~default:0 unit.layout_rows in
      let cols = Option.value ~default:0 unit.layout_cols in
      let max_slots = rows * cols in
      match String_utils.clean_option slot_opt with
      | None ->
          Error
            (Printf.sprintf "Slot is required for gridded storage unit '%s'."
               unit.name)
      | Some trimmed -> (
          match int_of_string_opt trimmed with
          | Some idx ->
              if idx >= 1 && idx <= max_slots then
                let zero = idx - 1 in
                let row = zero / cols in
                let col = zero mod cols in
                Ok (Some (format_grid_coordinate ~row ~col))
              else
                Error
                  (Printf.sprintf
                     "Slot index %d is out of bounds for '%s' (max %d)." idx
                     unit.name max_slots)
          | None -> (
              match Plate.parse_coordinate trimmed with
              | Ok (row, col) when row < rows && col < cols ->
                  Ok (Some (format_grid_coordinate ~row ~col))
              | Ok _ ->
                  Error
                    (Printf.sprintf
                       "Slot '%s' is out of bounds for '%s' (%dx%d)." trimmed
                       unit.name rows cols)
              | Error _ ->
                  Error
                    (Printf.sprintf
                       "Invalid grid slot '%s' for '%s' (expected e.g. A1 or \
                        1-%d)."
                       trimmed unit.name max_slots))))
  | Stack -> (
      let max_slots = Option.value ~default:0 unit.layout_rows in
      match String_utils.clean_option slot_opt with
      | None ->
          Error
            (Printf.sprintf "Slot is required for stacked storage unit '%s'."
               unit.name)
      | Some trimmed -> (
          let numeric = strip_slot_prefix trimmed in
          match int_of_string_opt numeric with
          | Some n when n >= 1 && n <= max_slots -> Ok (Some (string_of_int n))
          | Some n ->
              Error
                (Printf.sprintf
                   "Slot %d is out of bounds for '%s' (valid range: 1-%d)." n
                   unit.name max_slots)
          | None ->
              Error
                (Printf.sprintf
                   "Invalid stack slot '%s' for '%s' (expected 1-%d)." trimmed
                   unit.name max_slots)))

let format_path (nodes : storage_path_node list) =
  nodes |> List.map (fun n -> n.name) |> String.concat " › "

let format_short_path (nodes : storage_path_node list) =
  nodes |> List.map (fun n -> n.short_id) |> String.concat " / "

let default_templates : storage_unit_template list =
  [
    {
      name = "9x9 Cryobox (81-slot)";
      unit_type = Box;
      layout_kind = Grid;
      layout_rows = Some 9;
      layout_cols = Some 9;
    };
    {
      name = "10x10 Cryobox (100-slot)";
      unit_type = Box;
      layout_kind = Grid;
      layout_rows = Some 10;
      layout_cols = Some 10;
    };
    {
      name = "8x12 SBS Tube Rack (96-slot)";
      unit_type = Box;
      layout_kind = Grid;
      layout_rows = Some 8;
      layout_cols = Some 12;
    };
    {
      name = "12-Slot Plate Tower Rack";
      unit_type = Rack;
      layout_kind = Stack;
      layout_rows = Some 12;
      layout_cols = None;
    };
    {
      name = "4-Box Freezer Rack";
      unit_type = Rack;
      layout_kind = Stack;
      layout_rows = Some 4;
      layout_cols = None;
    };
    {
      name = "Standard Freezer Shelf";
      unit_type = Shelf;
      layout_kind = Unslotted;
      layout_rows = None;
      layout_cols = None;
    };
  ]
