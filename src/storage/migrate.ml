(** Database schema migrations. *)

open Caqti_request.Infix
open Caqti_type.Std
open Lwt_result.Syntax

(* ========================================================================== *)
(* CORE MIGRATION TYPES AND STATE TABLE                                       *)
(* ========================================================================== *)

type migration = {
  version : int;
  name : string;
  up : (module Caqti_lwt.CONNECTION) -> (unit, Caqti_error.t) result Lwt.t;
}

let create_schema_migrations_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS schema_migrations (
         version INT PRIMARY KEY,
         applied_at REAL NOT NULL DEFAULT (extract(epoch from now()))
     );
    |}

let get_applied_versions_query =
  (unit ->* int) "SELECT version FROM schema_migrations ORDER BY version ASC"

let insert_migration_version_query =
  (int ->. unit) "INSERT INTO schema_migrations (version) VALUES (?)"

let get_applied_versions (module Conn : Caqti_lwt.CONNECTION) =
  Conn.collect_list get_applied_versions_query ()

(* ========================================================================== *)
(* MIGRATION V1: INITIAL SCHEMA                                               *)
(* ========================================================================== *)

let create_projects_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS projects (
     id SERIAL PRIMARY KEY,
     uid TEXT NOT NULL UNIQUE,
     short_id TEXT UNIQUE NOT NULL,
     name TEXT NOT NULL,
     description TEXT,
     status TEXT NOT NULL DEFAULT 'Active',
     contact_name TEXT,
     owner TEXT,
     created_at REAL NOT NULL,
     updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
     );
   |}

let create_trigger_function =
  (unit ->. unit)
    {|
     CREATE OR REPLACE FUNCTION update_updated_at_column()
     RETURNS TRIGGER AS $$
     BEGIN
         NEW.updated_at = extract(epoch from now());
         RETURN NEW;
     END;
     $$ language 'plpgsql';
     |}

let drop_old_projects_trigger =
  (unit ->. unit)
    "DROP TRIGGER IF EXISTS update_projects_updated_at ON projects;"

let attach_projects_trigger =
  (unit ->. unit)
    {|
     CREATE TRIGGER update_projects_updated_at
     BEFORE UPDATE ON projects
     FOR EACH ROW
     EXECUTE PROCEDURE update_updated_at_column();
     |}

let create_users_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS users (
          id SERIAL PRIMARY KEY,
          uid TEXT NOT NULL UNIQUE,
          email TEXT NOT NULL UNIQUE,
          password_hash TEXT NOT NULL,
          role TEXT NOT NULL CHECK (role IN ('admin', 'lab_manager', 'project_manager', 'project_user')),
          created_at REAL NOT NULL,
          updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
      );
     |}

let drop_old_users_trigger =
  (unit ->. unit) "DROP TRIGGER IF EXISTS update_users_updated_at ON users;"

let attach_users_trigger =
  (unit ->. unit)
    {|
      CREATE TRIGGER update_users_updated_at
      BEFORE UPDATE ON users
      FOR EACH ROW
      EXECUTE PROCEDURE update_updated_at_column();
     |}

let create_project_users_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS project_users (
          id SERIAL PRIMARY KEY,
          project_id INT NOT NULL REFERENCES projects(id) ON DELETE CASCADE,
          user_id INT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
          UNIQUE(project_id, user_id)
      );
     |}

let create_samples_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS samples (
         id SERIAL PRIMARY KEY,
         uid TEXT NOT NULL UNIQUE,
         short_id TEXT UNIQUE NOT NULL,
         project_id INT NOT NULL REFERENCES projects(id) ON DELETE CASCADE,
         sample_type TEXT NOT NULL,
         status TEXT NOT NULL DEFAULT 'Active',
         category TEXT NOT NULL DEFAULT 'Experimental' CHECK (category IN ('Source', 'Experimental')),
         parent_sample_id INT REFERENCES samples(id) ON DELETE SET NULL,
         strain_id INT REFERENCES strains(id) ON DELETE SET NULL,
         created_at REAL NOT NULL,
         updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
     );
     |}

let drop_old_samples_trigger =
  (unit ->. unit) "DROP TRIGGER IF EXISTS update_samples_updated_at ON samples;"

let attach_samples_trigger =
  (unit ->. unit)
    {|
     CREATE TRIGGER update_samples_updated_at
     BEFORE UPDATE ON samples
     FOR EACH ROW
     EXECUTE PROCEDURE update_updated_at_column();
     |}

let create_result_categories_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS result_categories (
         id SERIAL PRIMARY KEY,
         uid TEXT NOT NULL UNIQUE,
         name TEXT NOT NULL UNIQUE,
         description TEXT
       );
     |}

let create_result_definitions_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS result_definitions (
         id SERIAL PRIMARY KEY,
         uid TEXT NOT NULL UNIQUE,
         short_id TEXT,
         name TEXT NOT NULL UNIQUE,
         description TEXT,
         data_type TEXT NOT NULL,
         unit TEXT,
         category_id INT REFERENCES result_categories(id) ON DELETE SET NULL,
         is_required BOOLEAN NOT NULL DEFAULT FALSE,
         created_at REAL NOT NULL,
         updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
       );
     |}

let create_result_values_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS result_values (
        id SERIAL PRIMARY KEY,
        uid TEXT NOT NULL UNIQUE,
        sample_id INT REFERENCES samples(id) ON DELETE CASCADE,
        plate_id INT REFERENCES plates(id) ON DELETE CASCADE,
        result_definition_id INT NOT NULL REFERENCES result_definitions(id) ON DELETE RESTRICT,
        value JSONB,
        created_at REAL NOT NULL,
        updated_at REAL NOT NULL DEFAULT (extract(epoch from now())),
        CONSTRAINT check_result_owner CHECK (
          (sample_id IS NOT NULL AND plate_id IS NULL) OR
          (sample_id IS NULL AND plate_id IS NOT NULL)
        )
      );
     |}

let drop_old_result_values_trigger =
  (unit ->. unit)
    "DROP TRIGGER IF EXISTS update_result_values_updated_at ON result_values;"

let attach_result_values_trigger =
  (unit ->. unit)
    {|
     CREATE TRIGGER update_result_values_updated_at
     BEFORE UPDATE ON result_values
     FOR EACH ROW
     EXECUTE PROCEDURE update_updated_at_column();
     |}

let create_products_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS products (
         id SERIAL PRIMARY KEY,
         uid TEXT NOT NULL UNIQUE,
         short_id TEXT NOT NULL,
         name TEXT NOT NULL UNIQUE,
         brand TEXT,
         manufacturer_part_number TEXT,
         description TEXT,
         created_at REAL NOT NULL,
         updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
       );
     |}

let create_plates_table =
  (unit ->. unit)
    {|
   CREATE TABLE IF NOT EXISTS plates (
       id SERIAL PRIMARY KEY,
       uid TEXT NOT NULL UNIQUE,
       short_id TEXT NOT NULL,
       name TEXT NOT NULL,
       project_id INT NOT NULL REFERENCES projects(id) ON DELETE CASCADE,
       product_id INT REFERENCES products(id) ON DELETE SET NULL,
       plate_format TEXT NOT NULL,
       created_at REAL NOT NULL,
       updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
     );
   |}

let drop_old_plates_trigger =
  (unit ->. unit) "DROP TRIGGER IF EXISTS update_plates_updated_at ON plates;"

let attach_plates_trigger =
  (unit ->. unit)
    {|
      CREATE TRIGGER update_plates_updated_at
      BEFORE UPDATE ON plates
      FOR EACH ROW
      EXECUTE PROCEDURE update_updated_at_column();
    |}

let create_wells_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS wells (
          id SERIAL PRIMARY KEY,
          plate_id INT NOT NULL REFERENCES plates(id) ON DELETE CASCADE,
          sample_id INT REFERENCES samples(id) ON DELETE SET NULL,
          coordinate TEXT NOT NULL,
          UNIQUE(plate_id, coordinate)
      );
     |}

let create_strains_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS strains (
          id SERIAL PRIMARY KEY,
          uid TEXT NOT NULL UNIQUE,
          species_name TEXT NOT NULL,
          strain_name TEXT NOT NULL,
          genotype TEXT,
          parent_strain_id INT,
          notes TEXT,
          created_at REAL NOT NULL,
          updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
      );
     |}

let drop_old_strains_trigger =
  (unit ->. unit) "DROP TRIGGER IF EXISTS update_strains_updated_at ON strains;"

let attach_strains_trigger =
  (unit ->. unit)
    {|
      CREATE TRIGGER update_strains_updated_at
      BEFORE UPDATE ON strains
      FOR EACH ROW
      EXECUTE PROCEDURE update_updated_at_column();
     |}

let create_external_db_definitions_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS external_db_definitions (
          id SERIAL PRIMARY KEY,
          uid TEXT NOT NULL UNIQUE,
          name TEXT NOT NULL,
          url_template TEXT,
          created_at REAL NOT NULL,
          updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
      );
     |}

let drop_old_external_db_definitions_trigger =
  (unit ->. unit)
    "DROP TRIGGER IF EXISTS update_external_db_definitions_updated_at ON \
     external_db_definitions;"

let attach_external_db_definitions_trigger =
  (unit ->. unit)
    {|
      CREATE TRIGGER update_external_db_definitions_updated_at
      BEFORE UPDATE ON external_db_definitions
      FOR EACH ROW
      EXECUTE PROCEDURE update_updated_at_column();
     |}

let create_strain_external_links_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS strain_external_links (
          id SERIAL PRIMARY KEY,
          uid TEXT NOT NULL UNIQUE,
          strain_id INT NOT NULL REFERENCES strains(id) ON DELETE CASCADE,
          external_db_definition_id INT NOT NULL REFERENCES external_db_definitions(id) ON DELETE CASCADE,
          value TEXT NOT NULL,
          created_at REAL NOT NULL
      );
     |}

let create_indices =
  List.map
    (fun (name, table, column) ->
      (unit ->. unit)
        (Printf.sprintf "CREATE INDEX IF NOT EXISTS %s ON %s (%s)" name table
           column))
    [
      ("idx_samples_project_id", "samples", "project_id");
      ("idx_samples_parent_sample_id", "samples", "parent_sample_id");
      ("idx_samples_strain_id", "samples", "strain_id");
      ("idx_plates_project_id", "plates", "project_id");
      ("idx_wells_sample_id", "wells", "sample_id");
      ("idx_result_values_sample_id", "result_values", "sample_id");
      ("idx_result_values_plate_id", "result_values", "plate_id");
      ( "idx_result_values_result_definition_id",
        "result_values",
        "result_definition_id" );
      ( "idx_strain_external_links_strain_id",
        "strain_external_links",
        "strain_id" );
      ( "idx_strain_external_links_external_db_definition_id",
        "strain_external_links",
        "external_db_definition_id" );
    ]

let m001_initial_schema (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec create_projects_table () in
  let* () = Conn.exec create_trigger_function () in
  let* () = Conn.exec drop_old_projects_trigger () in
  let* () = Conn.exec attach_projects_trigger () in
  let* () = Conn.exec create_users_table () in
  let* () = Conn.exec drop_old_users_trigger () in
  let* () = Conn.exec attach_users_trigger () in
  let* () = Conn.exec create_project_users_table () in
  let* () = Conn.exec create_strains_table () in
  let* () = Conn.exec drop_old_strains_trigger () in
  let* () = Conn.exec attach_strains_trigger () in
  let* () = Conn.exec create_samples_table () in
  let* () = Conn.exec drop_old_samples_trigger () in
  let* () = Conn.exec attach_samples_trigger () in
  let* () = Conn.exec create_products_table () in
  let* () = Conn.exec create_plates_table () in
  let* () = Conn.exec drop_old_plates_trigger () in
  let* () = Conn.exec attach_plates_trigger () in
  let* () = Conn.exec create_wells_table () in
  let* () = Conn.exec create_result_categories_table () in
  let* () = Conn.exec create_result_definitions_table () in
  let* () = Conn.exec create_result_values_table () in
  let* () = Conn.exec drop_old_result_values_trigger () in
  let* () = Conn.exec attach_result_values_trigger () in
  let* () = Conn.exec create_external_db_definitions_table () in
  let* () = Conn.exec drop_old_external_db_definitions_trigger () in
  let* () = Conn.exec attach_external_db_definitions_trigger () in
  let* () = Conn.exec create_strain_external_links_table () in
  Lwt_list.fold_left_s
    (fun acc query ->
      match acc with
      | Error e -> Lwt.return (Error e)
      | Ok () -> Conn.exec query ())
    (Ok ()) create_indices

(* ========================================================================== *)
(* MIGRATION V2: STATUS CONSTRAINTS                                           *)
(* ========================================================================== *)

let alter_projects_status =
  (unit ->. unit)
    "ALTER TABLE projects ADD CONSTRAINT projects_status_check CHECK (status \
     IN ('Pending', 'Active', 'Completed', 'Archived'))"

let alter_samples_status =
  (unit ->. unit)
    "ALTER TABLE samples ADD CONSTRAINT samples_status_check CHECK (status IN \
     ('Pending', 'Active', 'Completed', 'Archived'))"

let m002_add_status_constraints (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec alter_projects_status () in
  Conn.exec alter_samples_status ()

(* ========================================================================== *)
(* MIGRATION V3: PROJECT METADATA                                             *)
(* ========================================================================== *)

let alter_projects_add_metadata =
  (unit ->. unit) "ALTER TABLE projects ADD COLUMN metadata JSONB DEFAULT NULL"

let m003_add_project_metadata (module Conn : Caqti_lwt.CONNECTION) =
  Conn.exec alter_projects_add_metadata ()

(* ========================================================================== *)
(* MIGRATION V4: SYSTEM SETTINGS                                              *)
(* ========================================================================== *)

let create_system_settings_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS system_settings (
         id SERIAL PRIMARY KEY,
         key TEXT NOT NULL UNIQUE,
         value JSONB NOT NULL,
         description TEXT,
         updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
     );
    |}

let attach_system_settings_trigger =
  (unit ->. unit)
    {|
      CREATE TRIGGER update_system_settings_updated_at
      BEFORE UPDATE ON system_settings
      FOR EACH ROW
      EXECUTE PROCEDURE update_updated_at_column();
     |}

let seed_project_metadata_template =
  (unit ->. unit)
    "INSERT INTO system_settings (key, value, description) VALUES \
     ('project_metadata_template', '[]'::jsonb, 'Default metadata keys for new \
     projects') ON CONFLICT (key) DO NOTHING;"

let m004_system_settings (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec create_system_settings_table () in
  let* () = Conn.exec attach_system_settings_trigger () in
  Conn.exec seed_project_metadata_template ()

(* ========================================================================== *)
(* MIGRATION V5: COMMUNITIES                                                  *)
(* ========================================================================== *)

let create_communities_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS communities (
         id SERIAL PRIMARY KEY,
         uid TEXT NOT NULL UNIQUE,
         name TEXT NOT NULL,
         notes TEXT,
         metadata JSONB DEFAULT NULL,
         created_at REAL NOT NULL,
         updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
     );
    |}

let drop_old_communities_trigger =
  (unit ->. unit)
    "DROP TRIGGER IF EXISTS update_communities_updated_at ON communities;"

let attach_communities_trigger =
  (unit ->. unit)
    {|
     CREATE TRIGGER update_communities_updated_at
     BEFORE UPDATE ON communities
     FOR EACH ROW
     EXECUTE PROCEDURE update_updated_at_column();
    |}

let create_community_members_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS community_members (
         id SERIAL PRIMARY KEY,
         uid TEXT NOT NULL UNIQUE,
         community_id INT NOT NULL REFERENCES communities(id) ON DELETE CASCADE,
         strain_id INT REFERENCES strains(id) ON DELETE SET NULL,
         label TEXT NOT NULL,
         taxon_path TEXT,
         created_at REAL NOT NULL
     );
    |}

let create_community_external_links_table =
  (unit ->. unit)
    {|
     CREATE TABLE IF NOT EXISTS community_external_links (
         id SERIAL PRIMARY KEY,
         uid TEXT NOT NULL UNIQUE,
         community_id INT NOT NULL REFERENCES communities(id) ON DELETE CASCADE,
         external_db_definition_id INT NOT NULL REFERENCES external_db_definitions(id) ON DELETE CASCADE,
         value TEXT NOT NULL,
         created_at REAL NOT NULL
     );
    |}

let alter_samples_add_community_id =
  (unit ->. unit)
    "ALTER TABLE samples ADD COLUMN community_id INT REFERENCES \
     communities(id) ON DELETE SET NULL"

let create_community_indices =
  List.map
    (fun (name, table, column) ->
      (unit ->. unit)
        (Printf.sprintf "CREATE INDEX IF NOT EXISTS %s ON %s (%s)" name table
           column))
    [
      ("idx_samples_community_id", "samples", "community_id");
      ("idx_community_members_community_id", "community_members", "community_id");
      ("idx_community_members_strain_id", "community_members", "strain_id");
      ( "idx_community_external_links_community_id",
        "community_external_links",
        "community_id" );
    ]

let m005_communities (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec create_communities_table () in
  let* () = Conn.exec drop_old_communities_trigger () in
  let* () = Conn.exec attach_communities_trigger () in
  let* () = Conn.exec create_community_members_table () in
  let* () = Conn.exec create_community_external_links_table () in
  let* () = Conn.exec alter_samples_add_community_id () in
  Lwt_list.fold_left_s
    (fun acc query ->
      match acc with
      | Error e -> Lwt.return (Error e)
      | Ok () -> Conn.exec query ())
    (Ok ()) create_community_indices

(* ========================================================================== *)
(* MIGRATION V6: COMMUNITY METADATA TEMPLATE                                  *)
(* ========================================================================== *)

let seed_community_metadata_template =
  (unit ->. unit)
    "INSERT INTO system_settings (key, value, description) VALUES \
     ('community_metadata_template', '[]'::jsonb, 'Default metadata keys for \
     new communities') ON CONFLICT (key) DO NOTHING;"

let m006_community_metadata_template (module Conn : Caqti_lwt.CONNECTION) =
  Conn.exec seed_community_metadata_template ()

(* ========================================================================== *)
(* MIGRATION V7: SPLIT STRAIN SPECIES                                         *)
(* ========================================================================== *)

let m007_do_block =
  (unit ->. unit)
    {|
      DO $$
      BEGIN
        IF EXISTS (SELECT 1 FROM information_schema.columns WHERE table_name='strains' AND column_name='species_name') THEN
            ALTER TABLE strains ADD COLUMN IF NOT EXISTS genus TEXT;
            ALTER TABLE strains ADD COLUMN IF NOT EXISTS species TEXT;
            UPDATE strains SET genus = split_part(species_name, ' ', 1), species = COALESCE(NULLIF(substring(species_name from position(' ' in species_name) + 1), ''), 'unknown');
            ALTER TABLE strains ALTER COLUMN genus SET NOT NULL;
            ALTER TABLE strains ALTER COLUMN species SET NOT NULL;
            ALTER TABLE strains DROP COLUMN species_name;
        END IF;

        IF EXISTS (SELECT 1 FROM information_schema.columns WHERE table_name='community_members' AND column_name='taxon_path') THEN
            ALTER TABLE community_members RENAME COLUMN taxon_path TO taxon;
        END IF;
      END $$;
    |}

let m007_split_strain_species (module Conn : Caqti_lwt.CONNECTION) =
  Conn.exec m007_do_block ()

(* ========================================================================== *)
(* MIGRATION V8: SHORT ID COUNTERS                                            *)
(* ========================================================================== *)

let m008_check_duplicate_short_ids =
  (unit ->. unit)
    {|
      DO $body$
      DECLARE
        dup_report TEXT;
        ambiguous_report TEXT;
      BEGIN
        SELECT string_agg(
          format(
            'short_id=%L shared by plates: %s (Fix: UPDATE plates SET short_id = ''<new_short_id>'' WHERE id = <id>; and reprint label)',
            short_id,
            details
          ),
          E'\n'
        )
        INTO dup_report
        FROM (
          SELECT short_id,
                 string_agg(format('(id=%s, name=%L, project_id=%s)', id, name, project_id), ', ' ORDER BY id) AS details
          FROM plates
          GROUP BY short_id
          HAVING COUNT(*) > 1
        ) dups;

        IF dup_report IS NOT NULL THEN
          RAISE EXCEPTION E'Duplicate plates.short_id values found:\n%', dup_report;
        END IF;

        SELECT string_agg(
          format('sample short_id=%L prefix=%L matches both project id=%s and sample id=%s',
                 s.short_id, regexp_replace(s.short_id, '-\d+\Z', ''), p.id, owner.id),
          E'\n'
        )
        INTO ambiguous_report
        FROM samples s
        JOIN projects p ON p.short_id = regexp_replace(s.short_id, '-\d+\Z', '')
        JOIN samples owner ON owner.short_id = regexp_replace(s.short_id, '-\d+\Z', '');

        IF ambiguous_report IS NOT NULL THEN
          RAISE EXCEPTION E'Ambiguous sample short_id prefix matches both a project and a sample:\n%', ambiguous_report;
        END IF;
      END $body$;
    |}

let m008_add_plates_short_id_unique =
  (unit ->. unit)
    {|
      DO $body$
      BEGIN
        IF NOT EXISTS (
          SELECT 1 FROM pg_constraint WHERE conname = 'plates_short_id_key'
        ) THEN
          ALTER TABLE plates ADD CONSTRAINT plates_short_id_key UNIQUE (short_id);
        END IF;
      END $body$;
    |}

let m008_create_short_id_counters_table =
  (unit ->. unit)
    {|
      -- Note: scope_id intentionally has no foreign key constraint because it
      -- references projects(id) for source_sample/source_plate/experimental_plate
      -- and samples(id) for experimental_sample. Orphaned counter rows after a
      -- hard delete are harmless because SERIAL ids are never reused.
      CREATE TABLE IF NOT EXISTS short_id_counters (
          scope TEXT NOT NULL CHECK (scope IN ('source_sample', 'experimental_sample', 'source_plate', 'experimental_plate')),
          scope_id INT NOT NULL,
          last_value INT NOT NULL CHECK (last_value >= 1),
          PRIMARY KEY (scope, scope_id)
      );
    |}

let m008_backfill_experimental_samples =
  (unit ->. unit)
    {|
      INSERT INTO short_id_counters (scope, scope_id, last_value)
      SELECT 'experimental_sample', owner.id,
             MAX(CAST(substring(s.short_id from '-(\d+)\Z') AS INT))
      FROM samples s
      JOIN samples owner ON owner.short_id = regexp_replace(s.short_id, '-\d+\Z', '')
      WHERE CAST(substring(s.short_id from '-(\d+)\Z') AS INT) >= 1
      GROUP BY owner.id
      ON CONFLICT (scope, scope_id)
      DO UPDATE SET last_value = GREATEST(short_id_counters.last_value, EXCLUDED.last_value);
    |}

let m008_backfill_source_samples =
  (unit ->. unit)
    {|
      INSERT INTO short_id_counters (scope, scope_id, last_value)
      SELECT 'source_sample', p.id,
             MAX(CAST(substring(s.short_id from '-(\d+)\Z') AS INT))
      FROM samples s
      JOIN projects p ON p.short_id = regexp_replace(s.short_id, '-\d+\Z', '')
      WHERE CAST(substring(s.short_id from '-(\d+)\Z') AS INT) >= 1
      GROUP BY p.id
      ON CONFLICT (scope, scope_id)
      DO UPDATE SET last_value = GREATEST(short_id_counters.last_value, EXCLUDED.last_value);
    |}

let m008_backfill_plates =
  (unit ->. unit)
    {|
      INSERT INTO short_id_counters (scope, scope_id, last_value)
      SELECT CASE WHEN short_id LIKE 'S-%' THEN 'source_plate' ELSE 'experimental_plate' END,
             CAST(substring(short_id from '\A[SP]-(\d+)-') AS INT),
             MAX(CAST(substring(short_id from '-(\d+)\Z') AS INT))
      FROM plates
      WHERE short_id ~ '\A[SP]-\d+-\d+\Z'
        AND CAST(substring(short_id from '-(\d+)\Z') AS INT) >= 1
      GROUP BY 1, 2
      ON CONFLICT (scope, scope_id)
      DO UPDATE SET last_value = GREATEST(short_id_counters.last_value, EXCLUDED.last_value);
    |}

let m008_short_id_counters (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec m008_check_duplicate_short_ids () in
  let* () = Conn.exec m008_add_plates_short_id_unique () in
  let* () = Conn.exec m008_create_short_id_counters_table () in
  let* () = Conn.exec m008_backfill_experimental_samples () in
  let* () = Conn.exec m008_backfill_source_samples () in
  Conn.exec m008_backfill_plates ()

(* ========================================================================== *)
(* MIGRATION V9: UNIQUE RESULT VALUES PER ENTITY & DEFINITION                 *)
(* ========================================================================== *)

let m009_deduplicate_sample_result_values =
  (unit ->. unit)
    {|
      DELETE FROM result_values a
      USING result_values b
      WHERE a.sample_id IS NOT NULL
        AND a.sample_id = b.sample_id
        AND a.result_definition_id = b.result_definition_id
        AND a.id <> b.id
        AND (
          (a.value IS NULL AND b.value IS NOT NULL)
          OR ((a.value IS NULL) = (b.value IS NULL) AND a.id < b.id)
        );
    |}

let m009_deduplicate_plate_result_values =
  (unit ->. unit)
    {|
      DELETE FROM result_values a
      USING result_values b
      WHERE a.plate_id IS NOT NULL
        AND a.plate_id = b.plate_id
        AND a.result_definition_id = b.result_definition_id
        AND a.id <> b.id
        AND (
          (a.value IS NULL AND b.value IS NOT NULL)
          OR ((a.value IS NULL) = (b.value IS NULL) AND a.id < b.id)
        );
    |}

let m009_create_sample_result_unique_index =
  (unit ->. unit)
    {|
      CREATE UNIQUE INDEX IF NOT EXISTS idx_result_values_sample_def_unique
      ON result_values (sample_id, result_definition_id)
      WHERE sample_id IS NOT NULL;
    |}

let m009_create_plate_result_unique_index =
  (unit ->. unit)
    {|
      CREATE UNIQUE INDEX IF NOT EXISTS idx_result_values_plate_def_unique
      ON result_values (plate_id, result_definition_id)
      WHERE plate_id IS NOT NULL;
    |}

let m009_unique_result_values (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec m009_deduplicate_sample_result_values () in
  let* () = Conn.exec m009_deduplicate_plate_result_values () in
  let* () = Conn.exec m009_create_sample_result_unique_index () in
  Conn.exec m009_create_plate_result_unique_index ()

(* ========================================================================== *)
(* MIGRATION V10: ANALYSIS RUNS                                               *)
(* ========================================================================== *)

let m010_create_analysis_runs_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS analysis_runs (
          id SERIAL PRIMARY KEY,
          uid TEXT NOT NULL UNIQUE,
          project_id INT NOT NULL REFERENCES projects(id) ON DELETE CASCADE,
          tool_name TEXT NOT NULL DEFAULT 'Custom',
          tool_version TEXT,
          version_number INT NOT NULL CHECK (version_number >= 1),
          is_canonical BOOLEAN NOT NULL DEFAULT TRUE,
          storage_base_uri TEXT NOT NULL,
          dataset_checksum TEXT NOT NULL,
          pipeline_name TEXT,
          pipeline_config JSONB DEFAULT NULL,
          artifacts JSONB NOT NULL DEFAULT '{}'::jsonb,
          summary_metrics JSONB DEFAULT NULL,
          plate_media JSONB DEFAULT NULL,
          notes TEXT,
          created_by INT REFERENCES users(id) ON DELETE SET NULL,
          created_at REAL NOT NULL,
          updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
      );
    |}

let m010_drop_old_analysis_runs_trigger =
  (unit ->. unit)
    "DROP TRIGGER IF EXISTS update_analysis_runs_updated_at ON analysis_runs;"

let m010_attach_analysis_runs_trigger =
  (unit ->. unit)
    {|
      CREATE TRIGGER update_analysis_runs_updated_at
      BEFORE UPDATE ON analysis_runs
      FOR EACH ROW
      EXECUTE PROCEDURE update_updated_at_column();
    |}

let m010_create_analysis_runs_version_index =
  (unit ->. unit)
    {|
      CREATE UNIQUE INDEX IF NOT EXISTS idx_analysis_runs_version_per_project_tool
      ON analysis_runs (project_id, lower(tool_name), version_number);
    |}

let m010_create_analysis_runs_indices =
  (unit ->. unit)
    {|
      CREATE UNIQUE INDEX IF NOT EXISTS idx_analysis_runs_canonical_per_project_tool
      ON analysis_runs (project_id, lower(tool_name))
      WHERE is_canonical = TRUE;
    |}

let m010_analysis_runs (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec m010_create_analysis_runs_table () in
  let* () = Conn.exec m010_drop_old_analysis_runs_trigger () in
  let* () = Conn.exec m010_attach_analysis_runs_trigger () in
  let* () = Conn.exec m010_create_analysis_runs_version_index () in
  Conn.exec m010_create_analysis_runs_indices ()

(* ========================================================================== *)
(* MIGRATION V11: PLATE STATUS                                                *)
(* ========================================================================== *)

let m011_add_plates_status_column =
  (unit ->. unit)
    "ALTER TABLE plates ADD COLUMN IF NOT EXISTS status TEXT NOT NULL DEFAULT \
     'Active'"

let m011_add_plates_status_constraint =
  (unit ->. unit)
    {|
      DO $$
      BEGIN
        IF NOT EXISTS (
          SELECT 1 FROM pg_constraint WHERE conname = 'plates_status_check'
        ) THEN
          ALTER TABLE plates
          ADD CONSTRAINT plates_status_check
          CHECK (status IN ('Pending', 'Active', 'Completed', 'Archived'));
        END IF;
      END $$;
    |}

let m011_plate_status (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec m011_add_plates_status_column () in
  Conn.exec m011_add_plates_status_constraint ()

(* ========================================================================== *)
(* MIGRATION V12: STRAIN CLASSIFICATION (DOMAIN & TAXONOMIC GROUP)            *)
(* ========================================================================== *)

let m012_add_strains_domain_column =
  (unit ->. unit)
    "ALTER TABLE strains ADD COLUMN IF NOT EXISTS domain TEXT NOT NULL DEFAULT \
     'Unassigned'"

let m012_add_strains_taxonomic_group_column =
  (unit ->. unit)
    "ALTER TABLE strains ADD COLUMN IF NOT EXISTS taxonomic_group TEXT DEFAULT \
     NULL"

let m012_add_strains_domain_index =
  (unit ->. unit)
    "CREATE INDEX IF NOT EXISTS idx_strains_domain ON strains (domain)"

let m012_add_strains_taxonomic_group_index =
  (unit ->. unit)
    "CREATE INDEX IF NOT EXISTS idx_strains_taxonomic_group ON strains \
     (taxonomic_group)"

let m012_seed_strain_domains =
  (unit ->. unit)
    "INSERT INTO system_settings (key, value, description) VALUES \
     ('strain_domains', '[\"Fungi\", \"Bacteria\", \"Archaea\", \
     \"Algae\"]'::jsonb, 'Controlled dropdown options for strain domain') ON \
     CONFLICT (key) DO NOTHING;"

let m012_seed_strain_taxonomic_groups =
  (unit ->. unit)
    "INSERT INTO system_settings (key, value, description) VALUES \
     ('strain_taxonomic_groups', '[\"Yeast\", \"Filamentous Fungi\", \
     \"Macrofungi\"]'::jsonb, 'Controlled dropdown options for strain \
     taxonomic_group') ON CONFLICT (key) DO NOTHING;"

let m012_strain_classification (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec m012_add_strains_domain_column () in
  let* () = Conn.exec m012_add_strains_taxonomic_group_column () in
  let* () = Conn.exec m012_add_strains_domain_index () in
  let* () = Conn.exec m012_add_strains_taxonomic_group_index () in
  let* () = Conn.exec m012_seed_strain_domains () in
  Conn.exec m012_seed_strain_taxonomic_groups ()

(* ========================================================================== *)
(* MIGRATION V13: PHYSICAL SAMPLE & CONTAINER STORAGE                         *)
(* ========================================================================== *)

let m013_add_plates_container_type_column =
  (unit ->. unit)
    "ALTER TABLE plates ADD COLUMN IF NOT EXISTS container_type TEXT NOT NULL \
     DEFAULT 'Plate'"

let m013_add_plates_container_type_constraint =
  (unit ->. unit)
    {|
      DO $$
      BEGIN
        IF NOT EXISTS (
          SELECT 1 FROM pg_constraint WHERE conname = 'plates_container_type_check'
        ) THEN
          ALTER TABLE plates
          ADD CONSTRAINT plates_container_type_check
          CHECK (container_type IN ('Plate', 'Cryovial'));
        END IF;
      END $$;
    |}

let m013_drop_short_id_counters_scope_check =
  (unit ->. unit)
    "ALTER TABLE short_id_counters DROP CONSTRAINT IF EXISTS \
     short_id_counters_scope_check"

let m013_add_short_id_counters_scope_check =
  (unit ->. unit)
    "ALTER TABLE short_id_counters ADD CONSTRAINT \
     short_id_counters_scope_check CHECK (scope IN ('source_sample', \
     'experimental_sample', 'source_plate', 'experimental_plate', \
     'storage_unit'))"

let m013_create_storage_units_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS storage_units (
          id SERIAL PRIMARY KEY,
          uid TEXT NOT NULL UNIQUE,
          short_id TEXT NOT NULL UNIQUE,
          name TEXT NOT NULL,
          unit_type TEXT NOT NULL CHECK (unit_type IN ('Lab', 'Freezer', 'Shelf', 'Rack', 'Box')),
          parent_id INT REFERENCES storage_units(id) ON DELETE RESTRICT,
          parent_slot TEXT,
          layout_kind TEXT NOT NULL DEFAULT 'Unslotted' CHECK (layout_kind IN ('Unslotted', 'Grid', 'Stack')),
          layout_rows INT,
          layout_cols INT,
          notes TEXT,
          metadata JSONB DEFAULT NULL,
          created_at REAL NOT NULL,
          updated_at REAL NOT NULL DEFAULT (extract(epoch from now())),
          CONSTRAINT storage_units_layout_check CHECK (
            (layout_kind = 'Unslotted' AND layout_rows IS NULL AND layout_cols IS NULL) OR
            (layout_kind = 'Grid' AND layout_rows BETWEEN 1 AND 26 AND layout_cols BETWEEN 1 AND 99) OR
            (layout_kind = 'Stack' AND layout_rows BETWEEN 1 AND 200 AND layout_cols IS NULL)
          )
      );
    |}

let m013_drop_storage_units_trigger =
  (unit ->. unit)
    "DROP TRIGGER IF EXISTS update_storage_units_updated_at ON storage_units;"

let m013_attach_storage_units_trigger =
  (unit ->. unit)
    {|
      CREATE TRIGGER update_storage_units_updated_at
      BEFORE UPDATE ON storage_units
      FOR EACH ROW
      EXECUTE PROCEDURE update_updated_at_column();
    |}

let m013_storage_units_indices =
  [
    (unit ->. unit)
      "CREATE INDEX IF NOT EXISTS idx_storage_units_parent ON storage_units \
       (parent_id)";
    (unit ->. unit)
      "CREATE INDEX IF NOT EXISTS idx_storage_units_type ON storage_units \
       (unit_type)";
    (unit ->. unit)
      "CREATE UNIQUE INDEX IF NOT EXISTS idx_storage_units_parent_slot ON \
       storage_units (parent_id, UPPER(parent_slot)) WHERE parent_id IS NOT \
       NULL AND parent_slot IS NOT NULL";
  ]

let m013_create_storage_locations_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS storage_locations (
          id SERIAL PRIMARY KEY,
          uid TEXT NOT NULL UNIQUE,
          plate_id INT NOT NULL UNIQUE REFERENCES plates(id) ON DELETE CASCADE,
          storage_unit_id INT NOT NULL REFERENCES storage_units(id) ON DELETE RESTRICT,
          slot TEXT,
          notes TEXT,
          metadata JSONB DEFAULT NULL,
          created_at REAL NOT NULL,
          updated_at REAL NOT NULL DEFAULT (extract(epoch from now()))
      );
    |}

let m013_drop_storage_locations_trigger =
  (unit ->. unit)
    "DROP TRIGGER IF EXISTS update_storage_locations_updated_at ON \
     storage_locations;"

let m013_attach_storage_locations_trigger =
  (unit ->. unit)
    {|
      CREATE TRIGGER update_storage_locations_updated_at
      BEFORE UPDATE ON storage_locations
      FOR EACH ROW
      EXECUTE PROCEDURE update_updated_at_column();
    |}

let m013_storage_locations_indices =
  [
    (unit ->. unit)
      "CREATE INDEX IF NOT EXISTS idx_storage_locations_unit ON \
       storage_locations (storage_unit_id)";
    (unit ->. unit)
      "CREATE UNIQUE INDEX IF NOT EXISTS idx_storage_locations_unique_slot ON \
       storage_locations (storage_unit_id, UPPER(slot)) WHERE slot IS NOT NULL";
  ]

let m013_seed_storage_unit_templates =
  (unit ->. unit)
    {|
      INSERT INTO system_settings (key, value, description)
      VALUES (
        'storage_unit_templates',
        '[
          {"name": "9x9 Cryobox (81-slot)", "unit_type": "Box", "layout_kind": "Grid", "layout_rows": 9, "layout_cols": 9},
          {"name": "10x10 Cryobox (100-slot)", "unit_type": "Box", "layout_kind": "Grid", "layout_rows": 10, "layout_cols": 10},
          {"name": "8x12 SBS Tube Rack (96-slot)", "unit_type": "Box", "layout_kind": "Grid", "layout_rows": 8, "layout_cols": 12},
          {"name": "12-Slot Plate Tower Rack", "unit_type": "Rack", "layout_kind": "Stack", "layout_rows": 12},
          {"name": "4-Box Freezer Rack", "unit_type": "Rack", "layout_kind": "Stack", "layout_rows": 4},
          {"name": "Standard Freezer Shelf", "unit_type": "Shelf", "layout_kind": "Unslotted"}
        ]'::jsonb,
        'Reusable storage unit geometry templates for creating racks, boxes, and shelves'
      )
      ON CONFLICT (key) DO NOTHING;
    |}

let m013_sample_storage (module Conn : Caqti_lwt.CONNECTION) =
  let exec_all queries =
    Lwt_list.fold_left_s
      (fun acc q ->
        match acc with
        | Error e -> Lwt.return (Error e)
        | Ok () -> Conn.exec q ())
      (Ok ()) queries
  in
  let* () = Conn.exec m013_add_plates_container_type_column () in
  let* () = Conn.exec m013_add_plates_container_type_constraint () in
  let* () = Conn.exec m013_drop_short_id_counters_scope_check () in
  let* () = Conn.exec m013_add_short_id_counters_scope_check () in
  let* () = Conn.exec m013_create_storage_units_table () in
  let* () = Conn.exec m013_drop_storage_units_trigger () in
  let* () = Conn.exec m013_attach_storage_units_trigger () in
  let* () = exec_all m013_storage_units_indices in
  let* () = Conn.exec m013_create_storage_locations_table () in
  let* () = Conn.exec m013_drop_storage_locations_trigger () in
  let* () = Conn.exec m013_attach_storage_locations_trigger () in
  let* () = exec_all m013_storage_locations_indices in
  Conn.exec m013_seed_storage_unit_templates ()

(* ========================================================================== *)
(* MIGRATION V14: REVOCABLE PERSONAL ACCESS TOKENS                            *)
(* ========================================================================== *)

let m014_create_api_tokens_table =
  (unit ->. unit)
    {|
      CREATE TABLE IF NOT EXISTS api_tokens (
          id SERIAL PRIMARY KEY,
          uid TEXT NOT NULL UNIQUE,
          user_id INT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
          name TEXT NOT NULL,
          token_prefix TEXT NOT NULL,
          token_hash TEXT NOT NULL UNIQUE,
          scopes JSONB NOT NULL DEFAULT '["read"]'::jsonb,
          expires_at REAL,
          last_used_at REAL,
          revoked_at REAL,
          created_at REAL NOT NULL
      );
    |}

let m014_create_api_tokens_user_idx =
  (unit ->. unit)
    "CREATE INDEX IF NOT EXISTS idx_api_tokens_user_id ON api_tokens (user_id);"

let m014_api_tokens (module Conn : Caqti_lwt.CONNECTION) =
  let* () = Conn.exec m014_create_api_tokens_table () in
  Conn.exec m014_create_api_tokens_user_idx ()

(* ========================================================================== *)
(* MIGRATION V15: DOUBLE PRECISION TIMESTAMPS ON API_TOKENS                   *)
(* ========================================================================== *)

let m015_alter_api_tokens_timestamps =
  (unit ->. unit)
    {|
      ALTER TABLE api_tokens
        ALTER COLUMN expires_at TYPE DOUBLE PRECISION,
        ALTER COLUMN last_used_at TYPE DOUBLE PRECISION,
        ALTER COLUMN revoked_at TYPE DOUBLE PRECISION,
        ALTER COLUMN created_at TYPE DOUBLE PRECISION;
    |}

let m015_api_tokens_double_precision (module Conn : Caqti_lwt.CONNECTION) =
  Conn.exec m015_alter_api_tokens_timestamps ()

(* ========================================================================== *)
(* MIGRATION REGISTRY AND RUNNER                                              *)
(* ========================================================================== *)

let migrations =
  [
    { version = 1; name = "initial_schema"; up = m001_initial_schema };
    {
      version = 2;
      name = "add_status_constraints";
      up = m002_add_status_constraints;
    };
    {
      version = 3;
      name = "add_project_metadata";
      up = m003_add_project_metadata;
    };
    { version = 4; name = "system_settings"; up = m004_system_settings };
    { version = 5; name = "communities"; up = m005_communities };
    {
      version = 6;
      name = "community_metadata_template";
      up = m006_community_metadata_template;
    };
    {
      version = 7;
      name = "split_strain_species";
      up = m007_split_strain_species;
    };
    { version = 8; name = "short_id_counters"; up = m008_short_id_counters };
    {
      version = 9;
      name = "unique_result_values";
      up = m009_unique_result_values;
    };
    { version = 10; name = "analysis_runs"; up = m010_analysis_runs };
    { version = 11; name = "plate_status"; up = m011_plate_status };
    {
      version = 12;
      name = "strain_classification";
      up = m012_strain_classification;
    };
    { version = 13; name = "sample_storage"; up = m013_sample_storage };
    { version = 14; name = "api_tokens"; up = m014_api_tokens };
    {
      version = 15;
      name = "api_tokens_double_precision";
      up = m015_api_tokens_double_precision;
    };
  ]

(** [run ()] executes all pending database schema migrations. *)
let run () =
  let open Lwt.Syntax in
  let* () = Lwt_io.printl "Checking database schema..." in

  let runner (module Conn : Caqti_lwt.CONNECTION) =
    let open Lwt_result.Syntax in
    (* 1. Ensure the schema_migrations table exists *)
    let* () = Conn.exec create_schema_migrations_table () in

    (* 2. Fetch already applied versions *)
    let* applied_versions = get_applied_versions (module Conn) in

    (* 3. Run pending migrations in order *)
    Lwt_list.fold_left_s
      (fun acc migration ->
        match acc with
        | Error e -> Lwt.return (Error e)
        | Ok () ->
            if not (List.mem migration.version applied_versions) then
              let* _ =
                Lwt_io.printf "Applying migration %03d: %s...\n"
                  migration.version migration.name
                |> Lwt_result.ok
              in

              (* Run each migration's UP step in order. *)
              let* () = migration.up (module Conn) in

              (* And record that it was applied *)
              let* () =
                Conn.exec insert_migration_version_query migration.version
              in
              Lwt.return (Ok ())
            else Lwt.return (Ok ()))
      (Ok ()) migrations
  in

  let* result = Db.transaction runner in

  match result with
  | Ok () ->
      let* () = Lwt_io.printl "Database schema is up to date." in
      Lwt.return_unit
  | Error err ->
      let* () =
        Lwt_io.eprintf "FATAL: Database migration failed: %s\n"
          (Caqti_error.show err)
      in
      exit 1
