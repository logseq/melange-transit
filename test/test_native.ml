module Runner = Test_shared.Make (Transit_native.Transit.Json)

let test_incremental_writer_cache () =
  let open Transit_native.Transit.Json in
  let writer = make_writer () in
  let buffer = Buffer.create 64 in
  Buffer.add_char buffer '[';
  write_fragment writer buffer (Array [ Keyword "color"; String "x" ]);
  Buffer.add_char buffer ',';
  write_fragment writer buffer (Keyword "color");
  Buffer.add_char buffer ']';
  let encoded = Buffer.contents buffer in
  Runner.check_string "incremental writer preserves cache state"
    "[[\"~:color\",\"x\"],\"^0\"]" encoded;
  Runner.check_value "incremental writer output decodes"
    (Array [ Array [ Keyword "color"; String "x" ]; Keyword "color" ])
    (of_string encoded)

let () =
  Runner.run_fixed ();
  Runner.run_random_output "native";
  test_incremental_writer_cache ()
