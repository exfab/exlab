open Alcotest
open Exlab_core.Types
open Exlab_core.Export_data

let test_escape_csv_field () =
  let check_escape input expected =
    let actual = escape_csv_field input in
    Alcotest.(check string) ("Escaping '" ^ input ^ "'") expected actual
  in
  check_escape "simple" "simple";
  check_escape "with,comma" "\"with,comma\"";
  check_escape "with\"quote" "\"with\"\"quote\"";
  check_escape "with\nnewline" "\"with\nnewline\"";
  check_escape "a,b\"c\nd" "\"a,b\"\"c\nd\""

let test_plate_wells_to_csv_rows () =
  let rows = [ ("A1", Some "S1"); ("B2", None); ("C3", Some "S3") ] in
  let expected_csv =
    "Coordinate,Short ID\n" ^ "A1,S1\n" ^ "B2,\n" ^ "C3,S3\n"
  in
  let actual_csv = plate_wells_to_csv_rows rows in
  Alcotest.(check string) "CSV output for plate wells" expected_csv actual_csv

let test_samples_to_csv () =
  let samples =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "S1";
        project_id = 1;
        sample_type = "Type A";
        status = Active;
        category = Experimental;
        parent_sample_id = None;
        strain_id = None;
        community_id = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "S2";
        project_id = 1;
        sample_type = "Type B";
        status = Active;
        category = Experimental;
        parent_sample_id = None;
        strain_id = None;
        community_id = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let expected_csv =
    "ID,Short ID,Sample Type,Status\n" ^ "1,S1,Type A,Active\n"
    ^ "2,S2,Type B,Active\n"
  in
  let actual_csv = samples_to_csv samples in
  Alcotest.(check string) "CSV output for samples" expected_csv actual_csv

let test_samples_to_csv_empty () =
  let samples = [] in
  let expected_csv = "ID,Short ID,Sample Type,Status\n" in
  let actual_csv = samples_to_csv samples in
  Alcotest.(check string)
    "CSV output for empty samples list" expected_csv actual_csv

let test_projects_to_csv () =
  let projects =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "P1";
        name = "Project 1";
        description = None;
        status = Active;
        contact_name = None;
        owner = Some "Owner 1";
        metadata = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "P2";
        name = "Project 2, with comma";
        description = None;
        status = Archived;
        contact_name = None;
        owner = Some "Owner 2";
        metadata = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let expected_csv =
    "ID,Short ID,Name,Status,Owner\n" ^ "1,P1,Project 1,Active,Owner 1\n"
    ^ "2,P2,\"Project 2, with comma\",Archived,Owner 2\n"
  in
  let actual_csv = projects_to_csv projects in
  Alcotest.(check string) "CSV output for projects list" expected_csv actual_csv

let test_projects_to_csv_with_metadata () =
  let projects =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "P1";
        name = "Project 1";
        description = None;
        status = Active;
        contact_name = None;
        owner = Some "Owner 1";
        metadata =
          Some (`Assoc [ ("Client", `String "Acme"); ("Cost", `Int 100) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "P2";
        name = "Project 2";
        description = None;
        status = Archived;
        contact_name = None;
        owner = Some "Owner 2";
        metadata =
          Some (`Assoc [ ("Client", `String "Globex"); ("Urgent", `Bool true) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 3;
        uid = "uid3";
        short_id = "P3";
        name = "Project 3";
        description = None;
        status = Active;
        contact_name = None;
        owner = None;
        metadata = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let expected_csv =
    "ID,Short ID,Name,Status,Owner,Client,Cost,Urgent\n"
    ^ "1,P1,Project 1,Active,Owner 1,Acme,100,\n"
    ^ "2,P2,Project 2,Archived,Owner 2,Globex,,true\n"
    ^ "3,P3,Project 3,Active,,,,\n"
  in
  let actual_csv = projects_to_csv projects in
  Alcotest.(check string)
    "CSV output for projects with metadata" expected_csv actual_csv

let test_projects_to_csv_empty () =
  let projects = [] in
  let expected_csv = "ID,Short ID,Name,Status,Owner\n" in
  let actual_csv = projects_to_csv projects in
  Alcotest.(check string)
    "CSV output for empty projects list" expected_csv actual_csv

let test_products_to_csv () =
  let products =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "P1";
        name = "Product 1";
        brand = Some "Brand A";
        manufacturer_part_number = Some "PN1";
        description = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "P2";
        name = "Product 2, with comma";
        brand = Some "Brand B";
        manufacturer_part_number = Some "PN2";
        description = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 3;
        uid = "uid3";
        short_id = "P3";
        name = "Sparse Product";
        brand = None;
        manufacturer_part_number = None;
        description = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let expected_csv =
    "ID,Short ID,Name,Brand,Part Number,Created At\n"
    ^ "1,P1,Product 1,Brand A,PN1,0.\n"
    ^ "2,P2,\"Product 2, with comma\",Brand B,PN2,0.\n"
    ^ "3,P3,Sparse Product,,,0.\n"
  in
  let actual_csv = products_to_csv products in
  Alcotest.(check string) "CSV output for products list" expected_csv actual_csv

let test_products_to_csv_empty () =
  let products = [] in
  let expected_csv = "ID,Short ID,Name,Brand,Part Number,Created At\n" in
  let actual_csv = products_to_csv products in
  Alcotest.(check string)
    "CSV output for empty products list" expected_csv actual_csv

let test_result_definitions_to_csv () =
  let result_definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "OD600";
        description = None;
        data_type = ResultType.Float;
        unit = Some "AU";
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "RD2";
        name = "Boolean Flag";
        description = None;
        data_type = ResultType.Boolean;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let expected_csv =
    "ID,Short ID,Name,Category,Required,Data Type,Unit,Created At\n"
    ^ "1,RD1,OD600,No Category,False,Float,AU,0.\n"
    ^ "2,RD2,Boolean Flag,No Category,False,Boolean,,0.\n"
  in
  let actual_csv = result_definitions_to_csv result_definitions in
  Alcotest.(check string)
    "CSV output for result definitions list" expected_csv actual_csv

let test_result_definitions_to_csv_empty () =
  let result_definitions = [] in
  let expected_csv =
    "ID,Short ID,Name,Category,Required,Data Type,Unit,Created At\n"
  in
  let actual_csv = result_definitions_to_csv result_definitions in
  Alcotest.(check string)
    "CSV output for empty result definitions list" expected_csv actual_csv

let test_plate_wells_to_numeric_csv () =
  let rows = [ ("A1", Some "S1"); ("B2", None); ("C3", Some "S3") ] in
  let expected_csv =
    "well,sample_short_id\n" ^ "1,S1\n" ^ "10,\n" ^ "19,S3\n"
  in
  let actual_csv =
    plate_wells_to_numeric_csv
      (Exlab_core.Plate.validate_format "96-well" |> Result.get_ok)
      rows
  in
  Alcotest.(check string)
    "Numeric CSV output for plate wells" expected_csv actual_csv

let test_plate_wells_to_matrix_csv () =
  let rows = [ ("A1", Some "S1"); ("B2", Some "S2"); ("H12", Some "S3") ] in
  let expected_csv =
    ",1,2,3,4,5,6,7,8,9,10,11,12\n" ^ "A,S1,,,,,,,,,,,\n" ^ "B,,S2,,,,,,,,,,\n"
    ^ "C,,,,,,,,,,,,\n" ^ "D,,,,,,,,,,,,\n" ^ "E,,,,,,,,,,,,\n"
    ^ "F,,,,,,,,,,,,\n" ^ "G,,,,,,,,,,,,\n" ^ "H,,,,,,,,,,,,S3\n"
  in
  let actual_csv =
    plate_wells_to_matrix_csv
      (Exlab_core.Plate.validate_format "96-well" |> Result.get_ok)
      rows
  in
  Alcotest.(check string)
    "Matrix CSV output for plate wells" expected_csv actual_csv

let test_plate_results_to_csv () =
  let definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "OD600";
        description = None;
        data_type = ResultType.Float;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "RD2";
        name = "Notes";
        description = None;
        data_type = ResultType.String;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 3;
        uid = "uid3";
        short_id = "RD3";
        name = "Growth Curve";
        description = None;
        data_type = ResultType.FloatSeries;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let results =
    [
      {
        id = 1;
        uid = "r1";
        sample_id = None;
        plate_id = Some 1;
        result_definition_id = 1;
        value = Some (ResultPayload.Float 1.23);
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "r2";
        sample_id = None;
        plate_id = Some 1;
        result_definition_id = 2;
        value = Some (ResultPayload.String "some notes");
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 3;
        uid = "r3";
        sample_id = None;
        plate_id = Some 1;
        result_definition_id = 3;
        value = Some (ResultPayload.FloatSeries [ (1, 1.0); (2, 2.0) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let expected_csv =
    "Result Type,Value,Updated At\n\
     OD600,1.23,0.000000\n\
     Notes,some notes,0.000000\n\
     Growth \
     Curve,\"{\"\"type\"\":\"\"FloatSeries\"\",\"\"value\"\":[{\"\"time\"\":1,\"\"value\"\":1.0},{\"\"time\"\":2,\"\"value\"\":2.0}]}\",0.000000\n"
  in
  let actual_csv = plate_results_to_csv ~definitions results in
  Alcotest.(check string) "CSV output for plate results" expected_csv actual_csv

let test_plate_results_to_csv_iso_dates () =
  let definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "Collection Date";
        description = None;
        data_type = ResultType.Date;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "RD2";
        name = "Imaging Timestamp";
        description = None;
        data_type = ResultType.Datetime;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let results =
    [
      {
        id = 1;
        uid = "r1";
        sample_id = None;
        plate_id = Some 1;
        result_definition_id = 1;
        value = Some (ResultPayload.Date 1793664000.0);
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "r2";
        sample_id = None;
        plate_id = Some 1;
        result_definition_id = 2;
        value = Some (ResultPayload.Datetime 1793716200.0);
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let expected_csv =
    "Result Type,Value,Updated At\n\
     Collection Date,2026-11-03,0.000000\n\
     Imaging Timestamp,2026-11-03T14:30:00Z,0.000000\n"
  in
  let actual_csv = plate_results_to_csv ~definitions results in
  Alcotest.(check string)
    "CSV output formats Date and Datetime as ISO 8601" expected_csv actual_csv

let test_generate_longitudinal_matrix () =
  let definitions = [] in
  let samples = [] in
  let plates = [] in
  let wells = [] in
  let strains = [] in
  let results = [] in
  let matrix =
    generate_longitudinal_matrix ~definitions ~samples ~plates ~wells ~strains
      results
  in
  let expected_columns =
    [
      `Assoc
        [
          ("title", `String "Strain");
          ("data", `String "strain");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Source");
          ("data", `String "source");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Experimental");
          ("data", `String "experimental");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Plate");
          ("data", `String "plate");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Well_Pos");
          ("data", `String "well_pos");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Time_Point");
          ("data", `String "time_point");
          ("visible", `Bool true);
        ];
    ]
  in
  let expected =
    `Assoc [ ("columns", `List expected_columns); ("data", `List []) ]
  in
  Alcotest.(check string)
    "Empty Matrix columns and data"
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string matrix)

let test_generate_longitudinal_matrix () =
  let definitions = [] in
  let samples = [] in
  let plates = [] in
  let wells = [] in
  let strains = [] in
  let results = [] in
  let matrix =
    generate_longitudinal_matrix ~definitions ~samples ~plates ~wells ~strains
      results
  in
  let expected_columns =
    [
      `Assoc
        [
          ("title", `String "Strain");
          ("data", `String "strain");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Source");
          ("data", `String "source");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Experimental");
          ("data", `String "experimental");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Plate");
          ("data", `String "plate");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Well_Pos");
          ("data", `String "well_pos");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Time_Point");
          ("data", `String "time_point");
          ("visible", `Bool true);
        ];
    ]
  in
  let expected =
    `Assoc [ ("columns", `List expected_columns); ("data", `List []) ]
  in
  Alcotest.(check string)
    "Empty Matrix columns and data"
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string matrix)

let test_longitudinal_matrix_data () =
  let definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "OD600";
        description = None;
        data_type = ResultType.FloatSeries;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "RD2";
        name = "Media";
        description = None;
        data_type = ResultType.String;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let strains =
    [
      {
        id = 10;
        uid = "u10";
        genus = "G";
        species = "S";
        strain_name = "NC1";
        domain = "Unassigned";
        taxonomic_group = None;
        genotype = None;
        parent_strain_id = None;
        notes = None;
        external_links = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let samples =
    [
      {
        id = 100;
        uid = "u100";
        short_id = "UCR-1";
        project_id = 1;
        sample_type = "Source";
        status = Active;
        category = Source;
        parent_sample_id = None;
        strain_id = Some 10;
        community_id = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 101;
        uid = "u101";
        short_id = "UCR-1-01";
        project_id = 1;
        sample_type = "Exp";
        status = Active;
        category = Experimental;
        parent_sample_id = Some 100;
        strain_id = Some 10;
        community_id = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let plates =
    [
      {
        id = 200;
        uid = "u200";
        short_id = "Plt-1";
        name = "Plate 1";
        project_id = 1;
        product_id = None;
        plate_format = Well_96;
        container_type = Plate_container;
        status = Active;
        storage = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let wells =
    [ { id = 300; plate_id = 200; sample_id = Some 101; coordinate = "A1" } ]
  in
  let results =
    [
      {
        id = 1;
        uid = "r1";
        sample_id = Some 101;
        plate_id = None;
        result_definition_id = 1;
        value = Some (ResultPayload.FloatSeries [ (1, 0.12); (2, 0.45) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "r2";
        sample_id = Some 101;
        plate_id = None;
        result_definition_id = 2;
        value = Some (ResultPayload.String "glc");
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let matrix =
    generate_longitudinal_matrix ~definitions ~samples ~plates ~wells ~strains
      results
  in

  let expected_columns =
    [
      `Assoc
        [
          ("title", `String "Strain");
          ("data", `String "strain");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Source");
          ("data", `String "source");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Experimental");
          ("data", `String "experimental");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Plate");
          ("data", `String "plate");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Well_Pos");
          ("data", `String "well_pos");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Time_Point");
          ("data", `String "time_point");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "OD600");
          ("data", `String "def_1");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Media");
          ("data", `String "def_2");
          ("visible", `Bool true);
        ];
    ]
  in

  let expected_data =
    [
      `Assoc
        [
          ("strain", `String "NC1");
          ("source", `String "UCR-1");
          ("experimental", `String "UCR-1-01");
          ("plate", `String "Plt-1");
          ("well_pos", `String "A1");
          ("time_point", `Int 1);
          ("def_1", `Float 0.12);
          ("def_2", `String "glc");
        ];
      `Assoc
        [
          ("strain", `String "NC1");
          ("source", `String "UCR-1");
          ("experimental", `String "UCR-1-01");
          ("plate", `String "Plt-1");
          ("well_pos", `String "A1");
          ("time_point", `Int 2);
          ("def_1", `Float 0.45);
          ("def_2", `String "glc");
        ];
    ]
  in

  let expected =
    `Assoc
      [ ("columns", `List expected_columns); ("data", `List expected_data) ]
  in
  Alcotest.(check string)
    "Longitudinal matrix data"
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string matrix)

let test_longitudinal_matrix_filters_archived () =
  let definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "OD600";
        description = None;
        data_type = ResultType.FloatSeries;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let strains = [] in
  let samples =
    [
      {
        id = 101;
        uid = "u101";
        short_id = "UCR-1-01";
        project_id = 1;
        sample_type = "Exp";
        status = Archived;
        category = Experimental;
        parent_sample_id = None;
        strain_id = None;
        community_id = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let plates = [] in
  let wells = [] in
  let results =
    [
      {
        id = 1;
        uid = "r1";
        sample_id = Some 101;
        plate_id = None;
        result_definition_id = 1;
        value = Some (ResultPayload.FloatSeries [ (1, 0.12) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let matrix =
    generate_longitudinal_matrix ~definitions ~samples ~plates ~wells ~strains
      results
  in

  let expected_columns =
    [
      `Assoc
        [
          ("title", `String "Strain");
          ("data", `String "strain");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Source");
          ("data", `String "source");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Experimental");
          ("data", `String "experimental");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Plate");
          ("data", `String "plate");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Well_Pos");
          ("data", `String "well_pos");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Time_Point");
          ("data", `String "time_point");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "OD600");
          ("data", `String "def_1");
          ("visible", `Bool true);
        ];
    ]
  in

  let expected =
    `Assoc [ ("columns", `List expected_columns); ("data", `List []) ]
  in
  Alcotest.(check string)
    "Longitudinal matrix data filters archived"
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string matrix)

let test_longitudinal_matrix_plate_results () =
  let definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "OD600";
        description = None;
        data_type = ResultType.FloatSeries;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "RD2";
        name = "Media";
        description = None;
        data_type = ResultType.String;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let strains = [] in
  let samples =
    [
      {
        id = 101;
        uid = "u101";
        short_id = "UCR-1-01";
        project_id = 1;
        sample_type = "Exp";
        status = Active;
        category = Experimental;
        parent_sample_id = None;
        strain_id = None;
        community_id = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let plates =
    [
      {
        id = 200;
        uid = "u200";
        short_id = "Plt-1";
        name = "Plate 1";
        project_id = 1;
        product_id = None;
        plate_format = Well_96;
        container_type = Plate_container;
        status = Active;
        storage = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let wells =
    [ { id = 300; plate_id = 200; sample_id = Some 101; coordinate = "A1" } ]
  in
  let results =
    [
      {
        id = 1;
        uid = "r1";
        sample_id = Some 101;
        plate_id = None;
        result_definition_id = 1;
        value = Some (ResultPayload.FloatSeries [ (1, 0.12) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "r2";
        sample_id = None;
        plate_id = Some 200;
        result_definition_id = 2;
        value = Some (ResultPayload.String "glc");
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let matrix =
    generate_longitudinal_matrix ~definitions ~samples ~plates ~wells ~strains
      results
  in

  let expected_columns =
    [
      `Assoc
        [
          ("title", `String "Strain");
          ("data", `String "strain");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Source");
          ("data", `String "source");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Experimental");
          ("data", `String "experimental");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Plate");
          ("data", `String "plate");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Well_Pos");
          ("data", `String "well_pos");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Time_Point");
          ("data", `String "time_point");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "OD600");
          ("data", `String "def_1");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Media");
          ("data", `String "def_2");
          ("visible", `Bool true);
        ];
    ]
  in

  let expected_data =
    [
      `Assoc
        [
          ("strain", `String "");
          ("source", `String "");
          ("experimental", `String "UCR-1-01");
          ("plate", `String "Plt-1");
          ("well_pos", `String "A1");
          ("time_point", `Int 1);
          ("def_1", `Float 0.12);
          ("def_2", `String "glc");
        ];
    ]
  in

  let expected =
    `Assoc
      [ ("columns", `List expected_columns); ("data", `List expected_data) ]
  in
  Alcotest.(check string)
    "Longitudinal matrix data with plate results"
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string matrix)

let test_longitudinal_matrix_multiple_plates () =
  let definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "OD600";
        description = None;
        data_type = ResultType.Float;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let strains = [] in
  let samples =
    [
      {
        id = 101;
        uid = "u101";
        short_id = "EXP-1";
        project_id = 1;
        sample_type = "culture";
        status = Active;
        category = Experimental;
        parent_sample_id = None;
        strain_id = None;
        community_id = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let plates =
    [
      {
        id = 201;
        uid = "u201";
        short_id = "P-16-0001";
        name = "Plate 1";
        project_id = 1;
        product_id = None;
        plate_format = Well_96;
        container_type = Plate_container;
        status = Active;
        storage = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 202;
        uid = "u202";
        short_id = "P-16-0002";
        name = "Plate 2";
        project_id = 1;
        product_id = None;
        plate_format = Well_96;
        container_type = Plate_container;
        status = Active;
        storage = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let wells =
    [
      { id = 301; plate_id = 201; sample_id = Some 101; coordinate = "A1" };
      { id = 302; plate_id = 202; sample_id = Some 101; coordinate = "B2" };
    ]
  in
  let results =
    [
      {
        id = 1;
        uid = "r1";
        sample_id = Some 101;
        plate_id = None;
        result_definition_id = 1;
        value = Some (ResultPayload.FloatSeries [ (1, 0.5) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let matrix =
    generate_longitudinal_matrix ~definitions ~samples ~plates ~wells ~strains
      results
  in
  let expected_columns =
    [
      `Assoc
        [
          ("title", `String "Strain");
          ("data", `String "strain");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Source");
          ("data", `String "source");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Experimental");
          ("data", `String "experimental");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Plate");
          ("data", `String "plate");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Well_Pos");
          ("data", `String "well_pos");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Time_Point");
          ("data", `String "time_point");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "OD600");
          ("data", `String "def_1");
          ("visible", `Bool true);
        ];
    ]
  in
  let expected_data =
    [
      `Assoc
        [
          ("strain", `String "");
          ("source", `String "");
          ("experimental", `String "EXP-1");
          ("plate", `String "P-16-0001");
          ("well_pos", `String "A1");
          ("time_point", `Int 1);
          ("def_1", `Float 0.5);
        ];
      `Assoc
        [
          ("strain", `String "");
          ("source", `String "");
          ("experimental", `String "EXP-1");
          ("plate", `String "P-16-0002");
          ("well_pos", `String "B2");
          ("time_point", `Int 1);
          ("def_1", `Float 0.5);
        ];
    ]
  in
  let expected =
    `Assoc
      [ ("columns", `List expected_columns); ("data", `List expected_data) ]
  in
  Alcotest.(check string)
    "Longitudinal matrix with sample across multiple plates"
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string matrix)

let test_longitudinal_matrix_multiple_plates_with_distinct_plate_results () =
  let definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "OD600";
        description = None;
        data_type = ResultType.Float;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "RD2";
        name = "Batch";
        description = None;
        data_type = ResultType.String;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let strains = [] in
  let samples =
    [
      {
        id = 101;
        uid = "u101";
        short_id = "EXP-1";
        project_id = 1;
        sample_type = "culture";
        status = Active;
        category = Experimental;
        parent_sample_id = None;
        strain_id = None;
        community_id = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let plates =
    [
      {
        id = 201;
        uid = "u201";
        short_id = "P-16-0001";
        name = "Plate 1";
        project_id = 1;
        product_id = None;
        plate_format = Well_96;
        container_type = Plate_container;
        status = Active;
        storage = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 202;
        uid = "u202";
        short_id = "P-16-0002";
        name = "Plate 2";
        project_id = 1;
        product_id = None;
        plate_format = Well_96;
        container_type = Plate_container;
        status = Active;
        storage = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let wells =
    [
      { id = 301; plate_id = 201; sample_id = Some 101; coordinate = "A1" };
      { id = 302; plate_id = 202; sample_id = Some 101; coordinate = "B2" };
    ]
  in
  let results =
    [
      {
        id = 1;
        uid = "r1";
        sample_id = Some 101;
        plate_id = None;
        result_definition_id = 1;
        value = Some (ResultPayload.FloatSeries [ (1, 0.5); (2, 0.9) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "r2";
        sample_id = None;
        plate_id = Some 201;
        result_definition_id = 2;
        value = Some (ResultPayload.String "BatchA");
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 3;
        uid = "r3";
        sample_id = None;
        plate_id = Some 202;
        result_definition_id = 2;
        value = Some (ResultPayload.String "BatchB");
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let matrix =
    generate_longitudinal_matrix ~definitions ~samples ~plates ~wells ~strains
      results
  in
  let expected_columns =
    [
      `Assoc
        [
          ("title", `String "Strain");
          ("data", `String "strain");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Source");
          ("data", `String "source");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Experimental");
          ("data", `String "experimental");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Plate");
          ("data", `String "plate");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Well_Pos");
          ("data", `String "well_pos");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Time_Point");
          ("data", `String "time_point");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "OD600");
          ("data", `String "def_1");
          ("visible", `Bool true);
        ];
      `Assoc
        [
          ("title", `String "Batch");
          ("data", `String "def_2");
          ("visible", `Bool true);
        ];
    ]
  in
  let expected_data =
    [
      `Assoc
        [
          ("strain", `String "");
          ("source", `String "");
          ("experimental", `String "EXP-1");
          ("plate", `String "P-16-0001");
          ("well_pos", `String "A1");
          ("time_point", `Int 1);
          ("def_1", `Float 0.5);
          ("def_2", `String "BatchA");
        ];
      `Assoc
        [
          ("strain", `String "");
          ("source", `String "");
          ("experimental", `String "EXP-1");
          ("plate", `String "P-16-0001");
          ("well_pos", `String "A1");
          ("time_point", `Int 2);
          ("def_1", `Float 0.9);
          ("def_2", `String "BatchA");
        ];
      `Assoc
        [
          ("strain", `String "");
          ("source", `String "");
          ("experimental", `String "EXP-1");
          ("plate", `String "P-16-0002");
          ("well_pos", `String "B2");
          ("time_point", `Int 1);
          ("def_1", `Float 0.5);
          ("def_2", `String "BatchB");
        ];
      `Assoc
        [
          ("strain", `String "");
          ("source", `String "");
          ("experimental", `String "EXP-1");
          ("plate", `String "P-16-0002");
          ("well_pos", `String "B2");
          ("time_point", `Int 2);
          ("def_1", `Float 0.9);
          ("def_2", `String "BatchB");
        ];
    ]
  in
  let expected =
    `Assoc
      [ ("columns", `List expected_columns); ("data", `List expected_data) ]
  in
  Alcotest.(check string)
    "Longitudinal matrix with sample across multiple plates with plate results"
    (Yojson.Safe.to_string expected)
    (Yojson.Safe.to_string matrix)

let test_samples_to_csv_natural_sort () =
  let mk_sample id short_id =
    {
      id;
      uid = "uid" ^ string_of_int id;
      short_id;
      project_id = 1;
      sample_type = "Liquid Cell Culture";
      status = Active;
      category = Experimental;
      parent_sample_id = Some 1;
      strain_id = None;
      community_id = None;
      created_at = 0.0;
      updated_at = 0.0;
    }
  in
  let samples =
    [
      mk_sample 4 "UCR-001-0001-100";
      mk_sample 3 "UCR-001-0001-11";
      mk_sample 1 "UCR-001-0001-01";
      mk_sample 2 "UCR-001-0001-10";
    ]
  in
  let expected_csv =
    "ID,Short ID,Sample Type,Status\n"
    ^ "1,UCR-001-0001-01,Liquid Cell Culture,Active\n"
    ^ "2,UCR-001-0001-10,Liquid Cell Culture,Active\n"
    ^ "3,UCR-001-0001-11,Liquid Cell Culture,Active\n"
    ^ "4,UCR-001-0001-100,Liquid Cell Culture,Active\n"
  in
  Alcotest.(check string)
    "samples_to_csv sorts naturally by short_id" expected_csv
    (samples_to_csv samples)

let test_plates_to_csv_natural_sort () =
  let mk_plate id short_id =
    {
      id;
      uid = "u" ^ string_of_int id;
      short_id;
      name = "Plate " ^ string_of_int id;
      project_id = 1;
      product_id = None;
      plate_format = Well_96;
      container_type = Plate_container;
      status = Active;
      storage = None;
      created_at = 0.0;
      updated_at = 0.0;
    }
  in
  let plates =
    [
      mk_plate 4 "P-10-0001";
      mk_plate 3 "P-2-10000";
      mk_plate 2 "P-2-9999";
      mk_plate 1 "P-2-0001";
    ]
  in
  let expected_csv =
    "ID,Short ID,Name,Format,Container Type,Project ID,Storage\n"
    ^ "1,P-2-0001,Plate 1,96-well,Plate,1,\n"
    ^ "2,P-2-9999,Plate 2,96-well,Plate,1,\n"
    ^ "3,P-2-10000,Plate 3,96-well,Plate,1,\n"
    ^ "4,P-10-0001,Plate 4,96-well,Plate,1,\n"
  in
  Alcotest.(check string)
    "plates_to_csv sorts naturally by short_id" expected_csv
    (plates_to_csv plates)

let test_longitudinal_matrix_natural_sort () =
  let mk_exp id short_id =
    {
      id;
      uid = "u" ^ string_of_int id;
      short_id;
      project_id = 1;
      sample_type = "culture";
      status = Active;
      category = Experimental;
      parent_sample_id = None;
      strain_id = None;
      community_id = None;
      created_at = 0.0;
      updated_at = 0.0;
    }
  in
  let samples =
    [
      mk_exp 3 "UCR-001-0001-100";
      mk_exp 1 "UCR-001-0001-02";
      mk_exp 2 "UCR-001-0001-10";
    ]
  in
  let matrix =
    generate_longitudinal_matrix ~definitions:[] ~samples ~plates:[] ~wells:[]
      ~strains:[] []
  in
  let open Yojson.Safe.Util in
  let exp_ids =
    matrix |> member "data" |> to_list
    |> List.map (fun row -> row |> member "experimental" |> to_string)
  in
  Alcotest.(check (list string))
    "Longitudinal matrix sorts samples naturally by experimental short_id"
    [ "UCR-001-0001-02"; "UCR-001-0001-10"; "UCR-001-0001-100" ]
    exp_ids

let test_transfer_map_csv_natural_sort () =
  let rows =
    [
      {
        source_sample_short_id = "UCR-001-0001";
        source_plate_name = "Source 10";
        source_well = "A10";
        dest_plate_name = "Exp 2";
        dest_well = "A1";
        dest_sample_short_id = "UCR-001-0001-100";
      };
      {
        source_sample_short_id = "UCR-001-0001";
        source_plate_name = "Source 2";
        source_well = "A10";
        dest_plate_name = "Exp 1";
        dest_well = "A10";
        dest_sample_short_id = "UCR-001-0001-10";
      };
      {
        source_sample_short_id = "UCR-001-0001";
        source_plate_name = "Source 2";
        source_well = "A2";
        dest_plate_name = "Exp 1";
        dest_well = "A2";
        dest_sample_short_id = "UCR-001-0001-02";
      };
    ]
  in
  let lines = String.split_on_char '\n' (generate_transfer_map_csv rows) in
  let expected_lines =
    [
      "Source_Sample_ID,Source_Plate_Name,Source_Well,Dest_Plate_Name,Dest_Well,Experimental_Sample_ID";
      "UCR-001-0001,Source 2,A2,Exp 1,A2,UCR-001-0001-02";
      "UCR-001-0001,Source 2,A10,Exp 1,A10,UCR-001-0001-10";
      "UCR-001-0001,Source 10,A10,Exp 2,A1,UCR-001-0001-100";
    ]
  in
  Alcotest.(check (list string))
    "Transfer map CSV sorts naturally by plate and well" expected_lines lines

let test_strains_to_csv_classification () =
  let strains =
    [
      {
        id = 1;
        uid = "u1";
        genus = "Rhodotorula";
        species = "mucilaginosa";
        strain_name = "RHO-1";
        domain = "Fungi";
        taxonomic_group = Some "Yeast";
        genotype = None;
        parent_strain_id = None;
        notes = None;
        external_links = None;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let lines = String.split_on_char '\n' (strains_to_csv strains) in
  Alcotest.(check string)
    "Header includes domain and taxonomic_group"
    "id,uid,genus,species,strain_name,domain,taxonomic_group,genotype,parent_strain_id,notes,created_at,updated_at"
    (List.hd lines);
  Alcotest.(check string)
    "Row exports Fungi and Yeast"
    "1,u1,Rhodotorula,mucilaginosa,RHO-1,Fungi,Yeast,,,,0.000000,0.000000"
    (List.nth lines 1)

let suite =
  [
    ("CSV", [ test_case "Escape Field" `Quick test_escape_csv_field ]);
    ( "Strain Export",
      [
        test_case "Strains to CSV includes classification" `Quick
          test_strains_to_csv_classification;
      ] );
    ( "Plate Well Export",
      [
        test_case "Well to CSV" `Quick test_plate_wells_to_csv_rows;
        test_case "Plate wells to numeric CSV" `Quick
          test_plate_wells_to_numeric_csv;
        test_case "Plate wells to matrix CSV" `Quick
          test_plate_wells_to_matrix_csv;
        test_case "Plates to CSV natural sort" `Quick
          test_plates_to_csv_natural_sort;
        test_case "Transfer map CSV natural sort" `Quick
          test_transfer_map_csv_natural_sort;
      ] );
    ( "Sample Export",
      [
        test_case "Sample List to CSV" `Quick test_samples_to_csv;
        test_case "Empty Sample List to CSV" `Quick test_samples_to_csv_empty;
        test_case "Sample List to CSV natural sort" `Quick
          test_samples_to_csv_natural_sort;
      ] );
    ( "Project Export",
      [
        test_case "Project List to CSV" `Quick test_projects_to_csv;
        test_case "Empty Project List to CSV" `Quick test_projects_to_csv_empty;
        test_case "Project List with Metadata to CSV" `Quick
          test_projects_to_csv_with_metadata;
      ] );
    ( "Product Export",
      [
        test_case "Product List to CSV" `Quick test_products_to_csv;
        test_case "Empty Product List to CSV" `Quick test_products_to_csv_empty;
      ] );
    ( "Result Definition Export",
      [
        test_case "Result Definition List to CSV" `Quick
          test_result_definitions_to_csv;
        test_case "Empty Result Definition List to CSV" `Quick
          test_result_definitions_to_csv_empty;
      ] );
    ( "Plate Results Export",
      [
        test_case "Plate Results to CSV" `Quick test_plate_results_to_csv;
        test_case "Plate Results ISO Dates to CSV" `Quick
          test_plate_results_to_csv_iso_dates;
      ] );
    ( "Longitudinal Matrix Export",
      [
        test_case "Empty Matrix" `Quick test_generate_longitudinal_matrix;
        test_case "Data Matrix" `Quick test_longitudinal_matrix_data;
        test_case "Filters Archived" `Quick
          test_longitudinal_matrix_filters_archived;
        test_case "Plate Results" `Quick test_longitudinal_matrix_plate_results;
        test_case "Multiple Plates Per Sample" `Quick
          test_longitudinal_matrix_multiple_plates;
        test_case "Multiple Plates Per Sample Distinct Plate Results" `Quick
          test_longitudinal_matrix_multiple_plates_with_distinct_plate_results;
        test_case "Natural Sort Order" `Quick
          test_longitudinal_matrix_natural_sort;
      ] );
  ]

let test_plate_results_to_csv () =
  let definitions =
    [
      {
        id = 1;
        uid = "uid1";
        short_id = "RD1";
        name = "OD600";
        description = None;
        data_type = ResultType.Float;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "uid2";
        short_id = "RD2";
        name = "Notes";
        description = None;
        data_type = ResultType.String;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 3;
        uid = "uid3";
        short_id = "RD3";
        name = "Growth Curve";
        description = None;
        data_type = ResultType.FloatSeries;
        unit = None;
        category = None;
        is_required = false;
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let results =
    [
      {
        id = 1;
        uid = "r1";
        sample_id = None;
        plate_id = Some 1;
        result_definition_id = 1;
        value = Some (ResultPayload.Float 1.23);
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 2;
        uid = "r2";
        sample_id = None;
        plate_id = Some 1;
        result_definition_id = 2;
        value = Some (ResultPayload.String "some notes");
        created_at = 0.0;
        updated_at = 0.0;
      };
      {
        id = 3;
        uid = "r3";
        sample_id = None;
        plate_id = Some 1;
        result_definition_id = 3;
        value = Some (ResultPayload.FloatSeries [ (1, 1.0); (2, 2.0) ]);
        created_at = 0.0;
        updated_at = 0.0;
      };
    ]
  in
  let expected_csv =
    "Result Type,Value,Updated At\n\
     OD600,1.23,0.000000\n\
     Notes,some notes,0.000000\n\
     Growth \
     Curve,\"{\"\"type\"\":\"\"TimeSeries\"\",\"\"value\"\":[{\"\"time\"\":1,\"\"value\"\":{\"\"type\"\":\"\"Float\"\",\"\"value\"\":1}},{\"\"time\"\":2,\"\"value\"\":{\"\"type\"\":\"\"Float\"\",\"\"value\"\":2}}]}\",0.000000\n"
  in
  let actual_csv = plate_results_to_csv ~definitions results in
  Alcotest.(check string) "CSV output for plate results" expected_csv actual_csv
