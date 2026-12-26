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

  (* The alphabet is the contiguous ASCII range ['0'..'[']. Decode it
     arithmetically: cache references are repeated for nearly every keyword in
     storage payloads, and the previous per-character recursive lookup allocated
     a closure for each digit. *)
  let rec base44_decode_loop text len acc index =
    if index >= len then acc
    else begin
      let digit = Char.code text.[index] - Char.code '0' in
      if digit < 0 || digit >= 44 then
        decode_error ("invalid Transit cache code: " ^ text);
      base44_decode_loop text len ((acc * 44) + digit) (index + 1)
    end

  let base44_decode text = base44_decode_loop text (String.length text) 0 0

  let cacheable_any text = String.length text > 3

  let reset_write_cache_if_full cache =
    if cache.next_index = max_cache_entries then (
      Hashtbl.clear cache.values;
      Hashtbl.clear cache.keyword_tokens;
      Hashtbl.clear cache.symbol_tokens;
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
    write_json_string buffer (write_cache_any writer ("~#" ^ tag))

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

  let array_tag context tag =
    if String.length tag > 1 && Char.equal tag.[0] '^' then
      decode_cache_tag_ref context tag
    else if
      String.length tag > 2
      && Char.equal tag.[0] '~'
      && Char.equal tag.[1] '#'
    then Some (read_cache_tag context tag)
    else None

  let decode_map_key context key =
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

  type json_parser =
    { jp_text : string
    ; mutable jp_pos : int
    ; jp_array_shapes : (int, int * int) Hashtbl.t
    }

  let json_error parser message =
    decode_error (Printf.sprintf "%s at JSON byte %d" message parser.jp_pos)

  let json_eof parser = parser.jp_pos >= String.length parser.jp_text

  let json_peek parser =
    if json_eof parser then '\000' else parser.jp_text.[parser.jp_pos]

  let rec json_skip_ws parser =
    if not (json_eof parser) then
      match json_peek parser with
      | ' ' | '\t' | '\n' | '\r' ->
          parser.jp_pos <- parser.jp_pos + 1;
          json_skip_ws parser
      | _ -> ()

  let json_expect parser expected =
    if json_eof parser || parser.jp_text.[parser.jp_pos] <> expected then
      json_error parser (Printf.sprintf "expected %C" expected)
    else parser.jp_pos <- parser.jp_pos + 1

  let json_expect_literal parser literal =
    let len = String.length literal in
    if parser.jp_pos + len > String.length parser.jp_text
       || String.sub parser.jp_text parser.jp_pos len <> literal
    then json_error parser ("invalid JSON literal, expected " ^ literal);
    parser.jp_pos <- parser.jp_pos + len

  let json_hex_value parser offset =
    if offset + 4 > String.length parser.jp_text then
      json_error parser "unterminated unicode escape";
    let rec loop acc i =
      if i > offset + 3 then acc
      else
        let digit =
          match parser.jp_text.[i] with
          | '0' .. '9' as c -> Char.code c - Char.code '0'
          | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
          | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
          | _ -> json_error parser "invalid unicode escape"
        in
        loop ((acc lsl 4) lor digit) (i + 1)
    in
    loop 0 offset

  let add_utf8_raw buffer codepoint =
    if codepoint < 0x80 then Buffer.add_char buffer (Char.chr codepoint)
    else if codepoint < 0x800 then begin
      Buffer.add_char buffer (Char.chr (0xC0 lor (codepoint lsr 6)));
      Buffer.add_char buffer (Char.chr (0x80 lor (codepoint land 0x3F)))
    end
    else if codepoint < 0x10000 then begin
      Buffer.add_char buffer (Char.chr (0xE0 lor (codepoint lsr 12)));
      Buffer.add_char buffer (Char.chr (0x80 lor ((codepoint lsr 6) land 0x3F)));
      Buffer.add_char buffer (Char.chr (0x80 lor (codepoint land 0x3F)))
    end
    else begin
      Buffer.add_char buffer (Char.chr (0xF0 lor (codepoint lsr 18)));
      Buffer.add_char buffer (Char.chr (0x80 lor ((codepoint lsr 12) land 0x3F)));
      Buffer.add_char buffer (Char.chr (0x80 lor ((codepoint lsr 6) land 0x3F)));
      Buffer.add_char buffer (Char.chr (0x80 lor (codepoint land 0x3F)))
    end

  let parse_json_string parser =
    json_expect parser '"';
    let text = parser.jp_text in
    let len = String.length text in
    let start = parser.jp_pos in
    let rec find_end i =
      if i >= len then json_error parser "unterminated string";
      match text.[i] with
      | '"' -> i + 1
      | '\\' -> -(i + 1)
      | c when Char.code c < 0x20 -> json_error parser "unescaped control character"
      | _ -> find_end (i + 1)
    in
    let end_marker = find_end start in
    if end_marker > 0 then begin
      let end_pos = end_marker - 1 in
      parser.jp_pos <- end_pos + 1;
      String.sub text start (end_pos - start)
    end
    else begin
      let first_escape = (-end_marker) - 1 in
        let buffer = Buffer.create ((first_escape - start) + 16) in
        let flush_chunk chunk_start end_pos =
          if end_pos > chunk_start then
            Buffer.add_substring buffer text chunk_start (end_pos - chunk_start)
        in
        let rec loop i chunk_start =
          if i >= len then json_error parser "unterminated string";
          match text.[i] with
          | '"' ->
              flush_chunk chunk_start i;
              parser.jp_pos <- i + 1;
              Buffer.contents buffer
          | '\\' ->
              flush_chunk chunk_start i;
              if i + 1 >= len then json_error parser "unterminated escape";
              let next =
                match text.[i + 1] with
                | '"' -> Buffer.add_char buffer '"'; i + 2
                | '\\' -> Buffer.add_char buffer '\\'; i + 2
                | '/' -> Buffer.add_char buffer '/'; i + 2
                | 'b' -> Buffer.add_char buffer '\b'; i + 2
                | 'f' -> Buffer.add_char buffer '\012'; i + 2
                | 'n' -> Buffer.add_char buffer '\n'; i + 2
                | 'r' -> Buffer.add_char buffer '\r'; i + 2
                | 't' -> Buffer.add_char buffer '\t'; i + 2
                | 'u' ->
                    let code = json_hex_value parser (i + 2) in
                    let after_high = i + 6 in
                    if code >= 0xD800 && code <= 0xDBFF then begin
                      if after_high + 1 >= len
                         || text.[after_high] <> '\\'
                         || text.[after_high + 1] <> 'u'
                      then json_error parser "missing low surrogate escape";
                      let low = json_hex_value parser (after_high + 2) in
                      let after_low = after_high + 6 in
                      if low < 0xDC00 || low > 0xDFFF then
                        json_error parser "invalid low surrogate escape";
                      let codepoint =
                        0x10000 + ((code - 0xD800) lsl 10) + low - 0xDC00
                      in
                      add_utf8_raw buffer codepoint;
                      after_low
                    end
                    else begin
                      (* Yojson preserves a lone low surrogate as its three-byte
                         UTF-8 bit pattern even though it is not a scalar. *)
                      add_utf8_raw buffer code;
                      after_high
                    end
                | _ -> json_error parser "invalid escape"
              in
              loop next next
          | c when Char.code c < 0x20 -> json_error parser "unescaped control character"
          | _ -> loop (i + 1) chunk_start
        in
        loop first_escape start
    end

  let parse_json_number parser =
    let text = parser.jp_text in
    let len = String.length text in
    let start = parser.jp_pos in
    if json_peek parser = '-' then parser.jp_pos <- parser.jp_pos + 1;
    let digit_start = parser.jp_pos in
    if (not (json_eof parser)) && json_peek parser = '0' then begin
      parser.jp_pos <- parser.jp_pos + 1;
      if (not (json_eof parser)) && json_peek parser >= '0' && json_peek parser <= '9' then
        json_error parser "leading zero in number"
    end
    else
      while (not (json_eof parser)) && json_peek parser >= '0' && json_peek parser <= '9' do
        parser.jp_pos <- parser.jp_pos + 1
      done;
    if parser.jp_pos = digit_start then begin
      if String.sub text start (min 3 (len - start)) = "NaN" then begin
        parser.jp_pos <- start + 3;
        number_value nan
      end
      else if String.sub text start (min 8 (len - start)) = "Infinity" then begin
        parser.jp_pos <- start + 8;
        number_value infinity
      end
      else if String.sub text start (min 9 (len - start)) = "-Infinity" then begin
        parser.jp_pos <- start + 9;
        number_value neg_infinity
      end
      else json_error parser "invalid number"
    end
    else begin
      let floating =
        if (not (json_eof parser)) && json_peek parser = '.' then begin
          parser.jp_pos <- parser.jp_pos + 1;
          let fraction_start = parser.jp_pos in
          while (not (json_eof parser)) && json_peek parser >= '0' && json_peek parser <= '9' do
            parser.jp_pos <- parser.jp_pos + 1
          done;
          if parser.jp_pos = fraction_start then json_error parser "invalid number fraction";
          true
        end
        else false
      in
      let floating =
        if (not (json_eof parser)) && (json_peek parser = 'e' || json_peek parser = 'E') then begin
          parser.jp_pos <- parser.jp_pos + 1;
          if json_peek parser = '+' || json_peek parser = '-' then
            parser.jp_pos <- parser.jp_pos + 1;
          let exponent_start = parser.jp_pos in
          while (not (json_eof parser)) && json_peek parser >= '0' && json_peek parser <= '9' do
            parser.jp_pos <- parser.jp_pos + 1
          done;
          if parser.jp_pos = exponent_start then json_error parser "invalid number exponent";
          true
        end
        else floating
      in
      let digit_count = parser.jp_pos - digit_start in
      if (not floating) && digit_count <= 9 then begin
        let rec small_int acc i =
          if i >= parser.jp_pos then acc
          else
            small_int
              ((acc * 10) + Char.code text.[i] - Char.code '0')
              (i + 1)
        in
        let magnitude = small_int 0 digit_start in
        Int (if text.[start] = '-' then -magnitude else magnitude)
      end
      else begin
        let token = String.sub text start (parser.jp_pos - start) in
        if floating then (
          match float_of_string_opt token with
          | Some value -> number_value value
          | None -> json_error parser "invalid float")
        else (
          match int_of_string_opt token with
          | Some value
            when value >= (-2_147_483_647) - 1 && value <= 2_147_483_647 ->
              Int value
          | Some value -> number_value (Float.of_int value)
          | None -> (
              match float_of_string_opt token with
              | Some value -> number_value value
              | None -> json_error parser "invalid integer"))
      end
    end

  let copy_read_context context =
    (Hashtbl.copy context.cache, context.next_cache_index)

  let restore_read_context context (cache, next_index) =
    Hashtbl.clear context.cache;
    Hashtbl.iter (Hashtbl.add context.cache) cache;
    context.next_cache_index <- next_index

  let rec lex_skip_ws text pos =
    if pos < String.length text then
      match text.[pos] with
      | ' ' | '\t' | '\n' | '\r' -> lex_skip_ws text (pos + 1)
      | _ -> pos
    else pos

  and lex_skip_string text pos =
    let len = String.length text in
    let rec loop i =
      if i >= len then i
      else
        match text.[i] with
        | '\\' -> loop (min len (i + 2))
        | '"' -> i + 1
        | _ -> loop (i + 1)
    in
    loop (pos + 1)

  and lex_skip_atom text pos =
    let len = String.length text in
    let rec loop i =
      if i >= len then i
      else
        match text.[i] with
        | ' ' | '\t' | '\n' | '\r' | ',' | ']' | '}' -> i
        | _ -> loop (i + 1)
    in
    loop pos

  and lex_skip_value parser pos =
    let text = parser.jp_text in
    let pos = lex_skip_ws text pos in
    if pos >= String.length text then pos
    else
      match text.[pos] with
      | '"' -> lex_skip_string text pos
      | '[' ->
          let _, end_pos = lex_array_shape parser pos in
          end_pos
      | '{' -> lex_skip_object parser pos
      | _ -> lex_skip_atom text pos

  and lex_skip_object parser pos =
    let text = parser.jp_text in
    let len = String.length text in
    let rec entries pos =
      let pos = lex_skip_ws text pos in
      if pos >= len then pos
      else if text.[pos] = '}' then pos + 1
      else begin
        let pos =
          if text.[pos] = '"' then lex_skip_string text pos
          else lex_skip_value parser pos
        in
        let pos = lex_skip_ws text pos in
        let pos = if pos < len && text.[pos] = ':' then pos + 1 else pos in
        let pos = lex_skip_value parser pos in
        let pos = lex_skip_ws text pos in
        if pos < len && text.[pos] = ',' then entries (pos + 1)
        else if pos < len && text.[pos] = '}' then pos + 1
        else pos
      end
    in
    entries (pos + 1)

  and lex_array_shape parser open_pos =
    match Hashtbl.find_opt parser.jp_array_shapes open_pos with
    | Some shape -> shape
    | None ->
        let text = parser.jp_text in
        let len = String.length text in
        let first_pos = lex_skip_ws text (open_pos + 1) in
        let count, end_pos =
          if first_pos >= len then 0, first_pos
          else if text.[first_pos] = ']' then 0, first_pos + 1
          else begin
            let rec elements pos count =
              let pos = lex_skip_value parser pos in
              let count = count + 1 in
              let pos = lex_skip_ws text pos in
              if pos < len && text.[pos] = ',' then elements (pos + 1) count
              else if pos < len && text.[pos] = ']' then count, pos + 1
              else count, pos
            in
            elements first_pos 0
          end
        in
        let shape = count, end_pos in
        if first_pos < len && text.[first_pos] = '"' then
          Hashtbl.replace parser.jp_array_shapes open_pos shape;
        shape

  let array_has_exactly_two_elements parser open_pos =
    fst (lex_array_shape parser open_pos) = 2

  let rec parse_value context parser =
    json_skip_ws parser;
    if json_eof parser then json_error parser "unexpected end of input";
    match json_peek parser with
    | '"' -> decode_tagged_string context (parse_json_string parser)
    | '[' -> parse_array context parser
    | '{' -> parse_object context parser
    | 't' ->
        json_expect_literal parser "true";
        Bool true
    | 'f' ->
        json_expect_literal parser "false";
        Bool false
    | 'n' ->
        json_expect_literal parser "null";
        Null
    | '-' | '0' .. '9' | 'N' | 'I' -> parse_json_number parser
    | _ -> json_error parser "invalid JSON value"

  and parse_plain_array context parser =
    (* The opening bracket is already consumed. *)
    json_skip_ws parser;
    if json_peek parser = ']' then begin
      parser.jp_pos <- parser.jp_pos + 1;
      Array []
    end
    else begin
      let[@tail_mod_cons] rec elements () =
        let value = parse_value context parser in
        json_skip_ws parser;
        match json_peek parser with
        | ',' ->
            parser.jp_pos <- parser.jp_pos + 1;
            value :: elements ()
        | ']' ->
            parser.jp_pos <- parser.jp_pos + 1;
            [ value ]
        | _ -> raise (Decode_error (Printf.sprintf "expected array separator at JSON byte %d" parser.jp_pos))
      in
      Array (elements ())
    end

  and parse_map_key_value context parser =
    json_skip_ws parser;
    if json_peek parser = '"' then decode_map_key context (parse_json_string parser)
    else parse_value context parser

  and parse_string_key_map context parser =
    (* The array marker [^ ] is already consumed. *)
    let[@tail_mod_cons] rec entries () =
      let key = parse_map_key_value context parser in
      json_skip_ws parser;
      json_expect parser ',';
      let value = parse_value context parser in
      json_skip_ws parser;
      match json_peek parser with
      | ',' ->
          parser.jp_pos <- parser.jp_pos + 1;
          (key, value) :: entries ()
      | ']' ->
          parser.jp_pos <- parser.jp_pos + 1;
          [ key, value ]
      | _ -> raise (Decode_error (Printf.sprintf "expected map separator at JSON byte %d" parser.jp_pos))
    in
    Map (entries ())

  and parse_flat_map context parser =
    (* Used by ~#cmap: keys are regular transit values. *)
    json_skip_ws parser;
    if json_peek parser = ']' then begin
      parser.jp_pos <- parser.jp_pos + 1;
      Map []
    end
    else begin
      let[@tail_mod_cons] rec entries () =
        let key = parse_value context parser in
        json_skip_ws parser;
        json_expect parser ',';
        let value = parse_value context parser in
        json_skip_ws parser;
        match json_peek parser with
        | ',' ->
            parser.jp_pos <- parser.jp_pos + 1;
            (key, value) :: entries ()
        | ']' ->
            parser.jp_pos <- parser.jp_pos + 1;
            [ key, value ]
        | _ -> raise (Decode_error (Printf.sprintf "expected cmap separator at JSON byte %d" parser.jp_pos))
      in
      Map (entries ())
    end

  and parse_tagged_array_value context parser tag =
    json_skip_ws parser;
    match tag, json_peek parser with
    | "~#set", '[' ->
        parser.jp_pos <- parser.jp_pos + 1;
        (match parse_plain_array context parser with
         | Array values -> Set values
         | _ -> assert false)
    | "~#list", '[' ->
        parser.jp_pos <- parser.jp_pos + 1;
        (match parse_plain_array context parser with
         | Array values -> List values
         | _ -> assert false)
    | "~#cmap", '[' ->
        parser.jp_pos <- parser.jp_pos + 1;
        parse_flat_map context parser
    | _ ->
        Tagged (String.sub tag 2 (String.length tag - 2), parse_value context parser)

  and tagged_array_value tag value =
    match tag, value with
    | "~#'", value -> value
    | "~#set", Array values -> Set values
    | "~#list", Array values -> List values
    | "~#cmap", Array values ->
        let[@tail_mod_cons] rec pairs = function
          | key :: value :: rest -> (key, value) :: pairs rest
          | [] -> []
          | [ _ ] ->
              raise
                (Decode_error "Transit map expects an even number of entries")
        in
        Map (pairs values)
    | _ when String.length tag > 2 ->
        Tagged (String.sub tag 2 (String.length tag - 2), value)
    | _ -> decode_error ("invalid Transit array tag: " ^ tag)

  and parse_array_tail context parser =
    (* Parse one or more array elements through the closing bracket. *)
    let[@tail_mod_cons] rec elements () =
      let value = parse_value context parser in
      json_skip_ws parser;
      match json_peek parser with
      | ',' ->
          parser.jp_pos <- parser.jp_pos + 1;
          value :: elements ()
      | ']' ->
          parser.jp_pos <- parser.jp_pos + 1;
          [ value ]
      | _ -> raise (Decode_error (Printf.sprintf "expected array separator at JSON byte %d" parser.jp_pos))
    in
    elements ()

  and parse_cache_tag_array context parser after_open array_open tag =
    json_skip_ws parser;
    if tag = "~#set" || tag = "~#list" || tag = "~#cmap" then begin
      if array_has_exactly_two_elements parser array_open then begin
        json_expect parser ',';
        let value = parse_tagged_array_value context parser tag in
        json_skip_ws parser;
        json_expect parser ']';
        value
      end
      else begin
        parser.jp_pos <- after_open;
        parse_plain_array context parser
      end
    end
    else begin
      (* Cache references do not write to the read cache. Parse the remaining
         elements once, then use the element count to decide whether this is a
         tagged frame or a plain array whose first element is the cached tag
         string. *)
      match json_peek parser with
      | ']' ->
          parser.jp_pos <- parser.jp_pos + 1;
          Array [ String tag ]
      | ',' ->
          parser.jp_pos <- parser.jp_pos + 1;
          (match parse_array_tail context parser with
           | [ value ] -> tagged_array_value tag value
           | values -> Array (String tag :: values))
      | _ -> json_error parser "expected array separator"
    end

  and parse_raw_tagged_array context parser tag =
    json_skip_ws parser;
    json_expect parser ',';
    let value = parse_tagged_array_value context parser tag in
    json_skip_ws parser;
    json_expect parser ']';
    value

  and parse_array context parser =
    let array_open = parser.jp_pos in
    json_expect parser '[';
    json_skip_ws parser;
    if json_peek parser = ']' then begin
      parser.jp_pos <- parser.jp_pos + 1;
      Array []
    end
    else if json_peek parser <> '"' then parse_plain_array context parser
    else begin
      let after_open = parser.jp_pos in
      let first = parse_json_string parser in
      if first = "^ " then begin
        json_skip_ws parser;
        (match json_peek parser with
         | ']' ->
             parser.jp_pos <- parser.jp_pos + 1;
             Map []
         | ',' ->
             parser.jp_pos <- parser.jp_pos + 1;
             parse_string_key_map context parser
         | _ -> json_error parser "expected map entries")
      end
      else if first = "~#'" then begin
        json_skip_ws parser;
        json_expect parser ',';
        let value = parse_value context parser in
        json_skip_ws parser;
        json_expect parser ']';
        value
      end
      else if
        String.length first > 2
        && Char.equal first.[0] '~'
        && Char.equal first.[1] '#'
      then parse_raw_tagged_array context parser (read_cache_tag context first)
      else if String.length first > 1 && Char.equal first.[0] '^' then
        match array_tag context first with
        | Some tag -> parse_cache_tag_array context parser after_open array_open tag
        | None ->
            parser.jp_pos <- after_open;
            parse_plain_array context parser
      else begin
        parser.jp_pos <- after_open;
        parse_plain_array context parser
      end
    end

  and parse_verbose_tagged_value context parser tag =
    json_skip_ws parser;
    match tag, json_peek parser with
    | "~#'", _ -> parse_value context parser
    | "~#set", '[' ->
        parser.jp_pos <- parser.jp_pos + 1;
        (match parse_plain_array context parser with
         | Array values -> Set values
         | _ -> assert false)
    | "~#list", '[' ->
        parser.jp_pos <- parser.jp_pos + 1;
        (match parse_plain_array context parser with
         | Array values -> List values
         | _ -> assert false)
    | "~#cmap", '[' ->
        parser.jp_pos <- parser.jp_pos + 1;
        parse_flat_map context parser
    | _ when String.length tag > 2 ->
        Tagged (String.sub tag 2 (String.length tag - 2), parse_value context parser)
    | _ -> decode_error ("invalid Transit verbose tag: " ^ tag)

  and parse_object context parser =
    json_expect parser '{';
    json_skip_ws parser;
    if json_peek parser = '}' then begin
      parser.jp_pos <- parser.jp_pos + 1;
      Map []
    end
    else begin
      let object_start = parser.jp_pos in
      let first_key = parse_json_string parser in
      json_skip_ws parser;
      json_expect parser ':';
      let verbose_tag =
        if String.length first_key > 2
           && first_key.[0] = '~'
           && first_key.[1] = '#'
        then Some first_key
        else None
      in
      match verbose_tag with
      | Some tag ->
          let snapshot = copy_read_context context in
          let value = parse_verbose_tagged_value context parser tag in
          json_skip_ws parser;
          if json_peek parser = '}' then begin
            parser.jp_pos <- parser.jp_pos + 1;
            value
          end
          else begin
            restore_read_context context snapshot;
            parser.jp_pos <- object_start;
            parse_object_entries context parser
          end
      | None ->
          parser.jp_pos <- object_start;
          parse_object_entries context parser
    end

  and parse_object_entries context parser =
    let[@tail_mod_cons] rec entries () =
      let key = parse_json_string parser in
      json_skip_ws parser;
      json_expect parser ':';
      let key = decode_map_key context key in
      let value = parse_value context parser in
      json_skip_ws parser;
      match json_peek parser with
      | ',' ->
          parser.jp_pos <- parser.jp_pos + 1;
          json_skip_ws parser;
          (key, value) :: entries ()
      | '}' ->
          parser.jp_pos <- parser.jp_pos + 1;
          [ key, value ]
      | _ -> raise (Decode_error (Printf.sprintf "expected object separator at JSON byte %d" parser.jp_pos))
    in
    Map (entries ())

  let direct_of_string text =
    protect_decode (fun () ->
        let context = make_read_context () in
        let parser =
          { jp_text = text; jp_pos = 0; jp_array_shapes = Hashtbl.create 8 }
        in
        let value = parse_value context parser in
        json_skip_ws parser;
        if not (json_eof parser) then json_error parser "trailing input";
        value)


  let of_string = direct_of_string
end
