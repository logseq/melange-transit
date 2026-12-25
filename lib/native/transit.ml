module Json = struct
  include Transit_core.Json
  open Internal

  type edn = Melange_edn_native.any

  module Edn = Transit_edn.Make (Melange_edn_native)

  let to_edn = Edn.to_edn
  let of_edn = Edn.of_edn

  let max_safe_integer = 9_007_199_254_740_991L
  let min_safe_integer = Int64.neg max_safe_integer
  let min_ocaml_int = Int64.of_int min_int
  let max_ocaml_int = Int64.of_int max_int
  let min_transit_int_number = -2_147_483_648.
  let max_transit_int_number = 2_147_483_647.

  type cache = {
    values : (string, string) Hashtbl.t;
    keyword_tokens : (string, string) Hashtbl.t;
    symbol_tokens : (string, string) Hashtbl.t;
    tag_tokens : (string, string) Hashtbl.t;
    mutable next_index : int;
  }

  type write_context = {
    mode : mode;
    cache : cache;
  }

  type cached =
    | Cached_value of value
    | Cached_tag of string

  type read_context = {
    cache : (int, cached) Hashtbl.t;
    mutable next_cache_index : int;
  }

  let make_cache () =
    {
      values = Hashtbl.create 16;
      keyword_tokens = Hashtbl.create 16;
      symbol_tokens = Hashtbl.create 16;
      tag_tokens = Hashtbl.create 8;
      next_index = 0;
    }
  let make_write_context mode = { mode; cache = make_cache () }
  let make_read_context () =
    { cache = Hashtbl.create 16; next_cache_index = 0 }

  let max_cache_entries = 44 * 44

  let base44_digits =
    "0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ["

  let rec base44_encode index =
    let digit = base44_digits.[index mod 44] in
    let rest = index / 44 in
    if rest = 0 then String.make 1 digit else base44_encode rest ^ String.make 1 digit

  let base44_decode text =
    let value_of_char char =
      let rec loop index =
        if index = String.length base44_digits then
          decode_error ("invalid Transit cache code: " ^ text)
        else if Char.equal base44_digits.[index] char then index
        else loop (index + 1)
      in
      loop 0
    in
    let value = ref 0 in
    String.iter
      (fun char -> value := (!value * 44) + value_of_char char)
      text;
    !value

  let cacheable_any text = String.length text > 3

  let reset_write_cache_if_full cache =
    if cache.next_index = max_cache_entries then (
      Hashtbl.clear cache.values;
      Hashtbl.clear cache.keyword_tokens;
      Hashtbl.clear cache.symbol_tokens;
      Hashtbl.clear cache.tag_tokens;
      cache.next_index <- 0)

  let cache_reference_token index = "^" ^ base44_encode index

  let write_cache_any context text =
    if context.mode = Verbose || not (cacheable_any text) then text
    else (
      reset_write_cache_if_full context.cache;
      let token =
        try Hashtbl.find context.cache.values text with Not_found -> ""
      in
      if token <> "" then token
      else begin
        let index = context.cache.next_index in
        context.cache.next_index <- index + 1;
        Hashtbl.add context.cache.values text (cache_reference_token index);
        text
      end)

  (* Keywords and symbols dominate worker responses. Looking them up by their
     original text avoids allocating the prefixed representation on every
     cache hit while preserving the single Transit cache index sequence. *)
  let write_prefixed_cache_token context prefix table text =
    if context.mode = Verbose || String.length text + 2 <= 3 then prefix ^ text
    else (
      reset_write_cache_if_full context.cache;
      let token = try Hashtbl.find table text with Not_found -> "" in
      if token <> "" then token
      else begin
        let raw = prefix ^ text in
        let index = context.cache.next_index in
        context.cache.next_index <- index + 1;
        Hashtbl.add table text (cache_reference_token index);
        raw
      end)

  let add_read_cache_entry context entry =
    if context.next_cache_index = max_cache_entries then
      context.next_cache_index <- 0;
    Hashtbl.replace context.cache context.next_cache_index entry;
    context.next_cache_index <- context.next_cache_index + 1

  let read_cache_value context text value =
    if cacheable_any text then add_read_cache_entry context (Cached_value value);
    value

  let read_cache_tag context text =
    if cacheable_any text then add_read_cache_entry context (Cached_tag text);
    text

  let escaped_string text =
    if String.length text = 0 then text
    else
      match text.[0] with
      | '~' | '^' | '`' -> "~" ^ text
      | _ -> text

  let base64_decode text =
    let value = function
      | 'A' .. 'Z' as char -> Char.code char - Char.code 'A'
      | 'a' .. 'z' as char -> Char.code char - Char.code 'a' + 26
      | '0' .. '9' as char -> Char.code char - Char.code '0' + 52
      | '+' -> 62
      | '/' -> 63
      | char -> decode_error (Printf.sprintf "invalid base64 character: %C" char)
    in
    let len = String.length text in
    if len mod 4 <> 0 then decode_error "invalid base64 length";
    let output = Buffer.create ((len / 4) * 3) in
    let rec loop offset =
      if offset < len then (
        let c0 = value text.[offset] in
        let c1 = value text.[offset + 1] in
        let has_c2 = not (Char.equal text.[offset + 2] '=') in
        let has_c3 = not (Char.equal text.[offset + 3] '=') in
        let c2 = if has_c2 then value text.[offset + 2] else 0 in
        let c3 = if has_c3 then value text.[offset + 3] else 0 in
        Buffer.add_char output (Char.chr ((c0 lsl 2) lor (c1 lsr 4)));
        if has_c2 then
          Buffer.add_char output
            (Char.chr (((c1 land 0x0f) lsl 4) lor (c2 lsr 2)));
        if has_c3 then
          Buffer.add_char output
            (Char.chr (((c2 land 0x03) lsl 6) lor c3));
        loop (offset + 4))
    in
    loop 0;
    Buffer.contents output

  let iso_of_milliseconds milliseconds =
    let seconds = Int64.to_float milliseconds /. 1000. in
    match Ptime.of_float_s seconds with
    | None -> decode_error ("invalid Transit date: " ^ Int64.to_string milliseconds)
    | Some time ->
        let (year, month, day), ((hour, minute, second), _tz) =
          Ptime.to_date_time time
        in
        let millisecond =
          Int64.(to_int (rem (abs milliseconds) 1000L))
        in
        Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" year month day
          hour minute second millisecond

  let milliseconds_of_iso text =
    match Ptime.of_rfc3339 text with
    | Error _ -> decode_error ("invalid Transit date: " ^ text)
    | Ok (time, _tz_offset, _tz_count) ->
        let seconds = Ptime.to_float_s time in
        Int64.of_float (Float.round (seconds *. 1000.))

  let int64_is_safe_integer value =
    Int64.compare value min_safe_integer >= 0
    && Int64.compare value max_safe_integer <= 0

  let number_value value =
    match classify_float value with
    | FP_normal | FP_subnormal | FP_zero when Float.equal value (floor value) ->
        if value >= min_transit_int_number && value <= max_transit_int_number then
          Int (int_of_float value)
        else (
          let int64 = Int64.of_float value in
          if Float.equal (Int64.to_float int64) value then Int64 int64
          else Float value)
    | FP_normal | FP_subnormal | FP_zero | FP_nan | FP_infinite -> Float value

  (* Duplicate keys keep their first key representation and position but use
     their last value.  Hash buckets only narrow the equality search; key
     matching still uses structural equality so NaN and signed-zero behavior
     stays identical to the original list implementation. *)
  let iter_deduped_entries entries f =
    let buckets = Hashtbl.create 16 in
    let selected_rev = ref [] in
    List.iter
      (fun (key, value) ->
        let hash = Hashtbl.hash key in
        let bucket =
          match Hashtbl.find_opt buckets hash with
          | Some bucket -> bucket
          | None ->
              let bucket = ref [] in
              Hashtbl.add buckets hash bucket;
              bucket
        in
        let rec update = function
          | [] -> false
          | (existing_key, value_ref) :: rest ->
              if existing_key = key then begin
                value_ref := value;
                true
              end
              else update rest
        in
        if not (update !bucket) then begin
          let value_ref = ref value in
          bucket := (key, value_ref) :: !bucket;
          selected_rev := (key, value_ref) :: !selected_rev
        end)
      entries;
    List.iter
      (fun (key, value_ref) -> f (key, !value_ref))
      (List.rev !selected_rev)

  let key_string context value =
    match value with
    | Array _ | Map _ | Set _ | List _ | Tagged _ -> None
    | Keyword text ->
        Some (write_prefixed_cache_token context "~:" context.cache.keyword_tokens text)
    | Symbol text ->
        Some (write_prefixed_cache_token context "~$" context.cache.symbol_tokens text)
    | value ->
        let raw =
          match value with
          | Null -> "~_"
          | Bool true -> "~?t"
          | Bool false -> "~?f"
          | String text -> escaped_string text
          | Int value -> "~i" ^ string_of_int value
          | Int64 value -> "~i" ^ Int64.to_string value
          | Float value -> "~d" ^ Yojson.Safe.to_string (`Float value)
          | Binary text -> "~b" ^ base64_encode text
          | Big_decimal value -> "~f" ^ value
          | Big_int value -> "~n" ^ value
          | Date milliseconds ->
              (match context.mode with
              | Normal -> "~m" ^ Int64.to_string milliseconds
              | Verbose -> "~t" ^ iso_of_milliseconds milliseconds)
          | Uuid text -> "~u" ^ text
          | Uri text -> "~r" ^ text
          | Keyword _ | Symbol _ | Array _ | Map _ | Set _ | List _ | Tagged _ -> ""
        in
        Some (write_cache_any context raw)

  let stringable_key = function
    | Array _ | Map _ | Set _ | List _ | Tagged _ -> false
    | Null | Bool _ | String _ | Int _ | Int64 _ | Float _ | Binary _ | Keyword _
    | Symbol _ | Big_decimal _ | Big_int _ | Date _ | Uuid _ | Uri _ ->
        true

  let is_ground = function
    | Null | Bool _ | String _ | Int _ | Int64 _ | Float _ | Binary _ | Keyword _
    | Symbol _ | Big_decimal _ | Big_int _ | Date _ | Uuid _ | Uri _ ->
        true
    | Array _ | Map _ | Set _ | List _ | Tagged _ -> false

  let write_json_string buffer text = Yojson.Safe.write_string buffer text

  let write_int64_json buffer value =
    if int64_is_safe_integer value then
      if
        Int64.compare value min_ocaml_int >= 0
        && Int64.compare value max_ocaml_int <= 0
      then Yojson.Safe.write_int buffer (Int64.to_int value)
      else Buffer.add_string buffer (Int64.to_string value)
    else write_json_string buffer ("~i" ^ Int64.to_string value)

  let write_elements buffer values write_element =
    List.iteri
      (fun index value ->
        if index > 0 then Buffer.add_char buffer ',';
        write_element value)
      values

  (* Streaming writer.  Keeping one write context across fragments preserves
     the Transit string cache without materializing a Yojson tree. *)
  let rec write_value context buffer = function
    | Null -> Buffer.add_string buffer "null"
    | Bool value -> Yojson.Safe.write_bool buffer value
    | String text -> write_json_string buffer (escaped_string text)
    | Int value -> Yojson.Safe.write_int buffer value
    | Int64 value -> write_int64_json buffer value
    | Float value -> Yojson.Safe.write_float buffer value
    | Binary text -> write_json_string buffer ("~b" ^ base64_encode text)
    | Keyword text ->
        write_json_string buffer
          (write_prefixed_cache_token context "~:" context.cache.keyword_tokens text)
    | Symbol text ->
        write_json_string buffer
          (write_prefixed_cache_token context "~$" context.cache.symbol_tokens text)
    | Big_decimal text -> write_json_string buffer ("~f" ^ text)
    | Big_int text -> write_json_string buffer ("~n" ^ text)
    | Date milliseconds ->
        write_json_string buffer
          (match context.mode with
           | Normal -> "~m" ^ Int64.to_string milliseconds
           | Verbose -> "~t" ^ iso_of_milliseconds milliseconds)
    | Uuid text -> write_json_string buffer ("~u" ^ text)
    | Uri text -> write_json_string buffer ("~r" ^ text)
    | Array values ->
        Buffer.add_char buffer '[';
        write_elements buffer values (write_value context buffer);
        Buffer.add_char buffer ']'
    | Map entries -> write_map_value context buffer entries
    | Set values ->
        write_tagged_array context buffer "~#set" (Array values)
    | List values ->
        write_tagged_array context buffer "~#list" (Array values)
    | Tagged (tag, value) ->
        write_tagged_array context buffer ("~#" ^ tag) value

  and write_tagged_array context buffer tag value =
    let cached_tag = write_cache_any context tag in
    if context.mode = Verbose then begin
      Buffer.add_char buffer '{';
      write_json_string buffer tag;
      Buffer.add_char buffer ':';
      write_value context buffer value;
      Buffer.add_char buffer '}'
    end
    else begin
      Buffer.add_char buffer '[';
      write_json_string buffer cached_tag;
      Buffer.add_char buffer ',';
      write_value context buffer value;
      Buffer.add_char buffer ']'
    end

  and write_map_key context buffer key =
    match key_string context key with
    | Some key -> write_json_string buffer key
    | None ->
        invalid_arg
          "normal-mode Transit map keys must be stringable; use cmap for compound keys"

  and write_map_value context buffer entries =
    let write_entry first write_key_value (key, value) =
      if !first then first := false else Buffer.add_char buffer ',';
      write_key_value key value
    in
    if not (List.for_all (fun (key, _) -> stringable_key key) entries) then begin
      let tag = write_cache_any context "~#cmap" in
      Buffer.add_char buffer '[';
      write_json_string buffer tag;
      Buffer.add_string buffer ",[";
      let first = ref true in
      iter_deduped_entries entries
        (write_entry first (fun key value ->
          write_value context buffer key;
          Buffer.add_char buffer ',';
          write_value context buffer value));
      Buffer.add_string buffer "]]"
    end
    else if context.mode = Verbose then begin
      Buffer.add_char buffer '{';
      let first = ref true in
      iter_deduped_entries entries
        (write_entry first (fun key value ->
          write_map_key context buffer key;
          Buffer.add_char buffer ':';
          write_value context buffer value));
      Buffer.add_char buffer '}'
    end
    else begin
      Buffer.add_string buffer "[\"^ \"";
      iter_deduped_entries entries
        (fun (key, value) ->
          Buffer.add_char buffer ',';
          write_map_key context buffer key;
          Buffer.add_char buffer ',';
          write_value context buffer value);
      Buffer.add_char buffer ']'
    end

  type writer = write_context

  let make_writer ?(mode = Normal) () = make_write_context mode

  let write_fragment writer buffer value = write_value writer buffer value

  let write_tag writer buffer tag =
    write_json_string buffer
      (write_prefixed_cache_token writer "~#" writer.cache.tag_tokens tag)

  let write_root ?mode buffer value =
    let context = make_write_context (Option.value mode ~default:Normal) in
    if is_ground value then begin
      match context.mode with
      | Normal ->
          Buffer.add_char buffer '[';
          write_json_string buffer "~#'";
          Buffer.add_char buffer ',';
          write_value context buffer value;
          Buffer.add_char buffer ']'
      | Verbose ->
          Buffer.add_char buffer '{';
          write_json_string buffer "~#'";
          Buffer.add_char buffer ':';
          write_value context buffer value;
          Buffer.add_char buffer '}'
    end
    else write_value context buffer value

  let to_string ?mode value =
    let buffer = Buffer.create 4096 in
    write_root ?mode buffer value;
    Buffer.contents buffer

  let decode_cache_ref context text =
    let index_text = String.sub text 1 (String.length text - 1) in
    let index = base44_decode index_text in
    match Hashtbl.find_opt context.cache index with
    | Some (Cached_value value) -> value
    | Some (Cached_tag tag) -> String tag
    | None -> decode_error ("unknown Transit cache code: " ^ text)

  let decode_cache_tag_ref context text =
    let index_text = String.sub text 1 (String.length text - 1) in
    let index = base44_decode index_text in
    match Hashtbl.find_opt context.cache index with
    | Some (Cached_tag tag) -> Some tag
    | Some (Cached_value _) -> None
    | None -> decode_error ("unknown Transit cache code: " ^ text)

  let decode_tagged_string ?(cache_token = true) context text =
    let len = String.length text in
    if len = 0 then String text
    else if
      Char.equal text.[0] '^'
      && len > 1
      && not (Char.equal text.[1] ' ')
    then decode_cache_ref context text
    else if not (Char.equal text.[0] '~') then String text
    else if len = 1 then decode_error "invalid Transit escape"
    else
      let rep = String.sub text 2 (len - 2) in
      match text.[1] with
      | '~' | '^' | '`' -> String (String.sub text 1 (len - 1))
      | '_' -> Null
      | '?' -> (
          match rep with
          | "t" -> Bool true
          | "f" -> Bool false
          | _ -> decode_error ("invalid Transit boolean: " ^ text))
      | ':' ->
          if cache_token then read_cache_value context text (Keyword rep)
          else Keyword rep
      | '$' ->
          if cache_token then read_cache_value context text (Symbol rep)
          else Symbol rep
      | 'i' -> transit_int rep
      | 'n' -> Big_int rep
      | 'f' -> Big_decimal rep
      | 'd' -> (
          match float_of_string_opt rep with
          | Some value -> Float value
          | None -> decode_error ("invalid Transit double: " ^ text))
      | 'b' -> Binary (base64_decode rep)
      | 'm' -> (
          match Int64.of_string_opt rep with
          | Some milliseconds -> Date milliseconds
          | None -> decode_error ("invalid Transit date: " ^ text))
      | 't' -> Date (milliseconds_of_iso rep)
      | 'u' -> Uuid rep
      | 'r' -> Uri rep
      | 'c' -> String rep
      | _ -> decode_error ("unsupported Transit tag: " ^ text)

  let rec value_of_yojson context = function
    | `Null -> Null
    | `Bool value -> Bool value
    | `Int value -> number_value (Float.of_int value)
    | `Intlit value -> transit_int value
    | `Float value -> number_value value
    | `String text -> decode_tagged_string context text
    | `List values -> value_of_array context values
    | `Assoc [ (tag, value) ]
      when String.length tag > 2
           && Char.equal tag.[0] '~'
           && Char.equal tag.[1] '#' ->
        verbose_tagged_value context tag value
    | `Assoc entries ->
        Map
          (List.map
             (fun (key, value) ->
               let key = decode_map_key context key in
               let value = value_of_yojson context value in
               (key, value))
             entries)
    | `Tuple _ | `Variant _ ->
        decode_error "Transit JSON must be standard JSON"

  and value_of_array context = function
    | [ `String "~#'"; value ] -> value_of_yojson context value
    | `String "^ " :: values -> map_of_string_key_flat_array context values
    | [ `String raw_tag; value ] -> (
        match array_tag context raw_tag with
        | Some tag -> tagged_array_value context tag value
        | None ->
            let first = value_of_yojson context (`String raw_tag) in
            let second = value_of_yojson context value in
            Array [ first; second ])
    | values -> Array (List.map (value_of_yojson context) values)

  and tagged_array_value context tag value =
    match tag, value with
    | "~#set", `List values -> Set (List.map (value_of_yojson context) values)
    | "~#list", `List values -> List (List.map (value_of_yojson context) values)
    | "~#cmap", `List values -> map_of_flat_array context values
    | _ ->
        Tagged (String.sub tag 2 (String.length tag - 2), value_of_yojson context value)

  and map_of_flat_array context values =
    let rec loop acc = function
      | [] -> Map (List.rev acc)
      | key :: value :: rest ->
          let key = value_of_yojson context key in
          let value = value_of_yojson context value in
          loop ((key, value) :: acc) rest
      | [ _ ] -> decode_error "Transit map expects an even number of entries"
    in
    loop [] values

  and map_of_string_key_flat_array context values =
    let rec loop acc = function
      | [] -> Map (List.rev acc)
      | `String key :: value :: rest ->
          let key = decode_map_key context key in
          let value = value_of_yojson context value in
          loop ((key, value) :: acc) rest
      | key :: value :: rest ->
          let key = value_of_yojson context key in
          let value = value_of_yojson context value in
          loop ((key, value) :: acc) rest
      | [ _ ] -> decode_error "Transit map expects an even number of entries"
    in
    loop [] values

  and array_tag context tag =
    if String.length tag > 1 && Char.equal tag.[0] '^' then
      decode_cache_tag_ref context tag
    else if
      String.length tag > 2
      && Char.equal tag.[0] '~'
      && Char.equal tag.[1] '#'
    then Some (read_cache_tag context tag)
    else None

  and decode_map_key context key =
    let len = String.length key in
    if
      len > 1
      && len <= 3
      && Char.equal key.[0] '^'
      && not (Char.equal key.[1] ' ')
    then decode_cache_ref context key
    else if Char.equal key.[0] '^' then
      (* a >3-char key starting with '^' is a literal string key, not a
         cache reference (transit-js: isCacheable wins over isCacheCode
         for map keys) *)
      read_cache_value context key (String key)
    else
      let value = decode_tagged_string ~cache_token:false context key in
      read_cache_value context key value

  and verbose_tagged_value context tag value =
    match tag, value with
    | "~#'", value -> value_of_yojson context value
    | "~#set", `List values -> Set (List.map (value_of_yojson context) values)
    | "~#list", `List values -> List (List.map (value_of_yojson context) values)
    | "~#cmap", `List values -> map_of_flat_array context values
    | _ when String.length tag > 2 ->
        Tagged (String.sub tag 2 (String.length tag - 2), value_of_yojson context value)
    | _ -> decode_error ("invalid Transit verbose tag: " ^ tag)

  let of_string text =
    protect_decode (fun () ->
        text |> Yojson.Safe.from_string |> value_of_yojson (make_read_context ()))
end
