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
    (of_string encoded);
  let writer = make_writer () in
  let buffer = Buffer.create 64 in
  Buffer.add_char buffer '[';
  write_tag writer buffer "point";
  Buffer.add_char buffer ',';
  let inner = Tagged ("point", Array []) in
  write_fragment writer buffer inner;
  Buffer.add_char buffer ']';
  let nested = Tagged ("point", inner) in
  Runner.check_string "incremental and nested tags share cache entries"
    (to_string nested) (Buffer.contents buffer);
  Runner.check_value "incremental writer writes cached tags"
    nested
    (of_string (Buffer.contents buffer))

let test_incremental_writer_map_keys () =
  let open Transit_native.Transit.Json in
  let writer = make_writer () in
  let buffer = Buffer.create 128 in
  Buffer.add_char buffer '[';
  Buffer.add_string buffer "[\"^ \"";
  Buffer.add_char buffer ',';
  write_map_key writer buffer (String "abcdef");
  Buffer.add_char buffer ',';
  write_fragment writer buffer (Int 1);
  Buffer.add_string buffer "],";
  write_fragment writer buffer (Keyword "color");
  Buffer.add_char buffer ',';
  write_fragment writer buffer (Keyword "color");
  Buffer.add_char buffer ']';
  let encoded = Buffer.contents buffer in
  Runner.check_value "incremental map keys preserve cache indexes"
    (Array
       [
         Map [ (String "abcdef", Int 1) ];
         Keyword "color";
         Keyword "color";
       ])
    (of_string encoded)

let test_duplicate_keys_keep_first_representation () =
  let open Transit_native.Transit.Json in
  let encoded =
    to_string
      (Map [ (Float 0.0, String "zero"); (Float (-0.0), String "negative-zero") ])
  in
  Runner.check_string "duplicate keys keep the first key representation"
    "[\"^ \",\"~d0.0\",\"negative-zero\"]" encoded


let test_cached_collection_tag_payload () =
  let open Transit_native.Transit.Json in
  Runner.check_value "cached collection tag payload"
    (Array
       [
         List [ Int 0 ];
         List [ String "~#list"; String "x" ];
       ])
    (of_string "[[\"~#list\",[0]],[\"^0\",[\"^0\",\"x\"]]]")

let () =
  Runner.run_fixed ();
  Runner.run_random_output "native";
  test_incremental_writer_cache ();
  test_incremental_writer_map_keys ();
  test_duplicate_keys_keep_first_representation ();
  test_cached_collection_tag_payload ()
