(* bpe.ml — BPE tokenizer compatible with HuggingFace tokenizer.json format.
   Supports GPT-2, Gemma 3, Qwen 3, and SmolLM2 tokenizers. *)

(* --------------------------------------------------------------------------
   Internal types
   -------------------------------------------------------------------------- *)

type pre_tokenizer =
  | Byte_level of { add_prefix_space : bool; use_regex : bool }
  | Digits of { individual_digits : bool }
  | Split of { pattern : Pcre.regexp; behavior : string; invert : bool }
  | Metaspace of { replacement : string; prepend_scheme : string }
  | Pre_sequence of pre_tokenizer list

type normalizer =
  | No_normalizer
  | Prepend of string
  | Replace of { pattern : Pcre.regexp; content : string }
  | NFC
  | NFKC
  | Norm_sequence of normalizer list

type decoder_config =
  | Byte_level_decoder
  | Metaspace_decoder of { replacement : string; prepend_scheme : string }
  | Replace_decoder of { pattern : Pcre.regexp; content : string }
  | Decoder_sequence of decoder_config list
  | Strip_decoder of { content : string; start : int; stop : int }
  | Fuse_decoder
  | Byte_fallback_decoder

type t = {
  vocab : (string, int) Hashtbl.t;
  id_to_token : (int, string) Hashtbl.t;
  merges : (string * string, int) Hashtbl.t;
  normalizer : normalizer;
  pre_tokenizer : pre_tokenizer;
  decoder_config : decoder_config;
  added_tokens : (string, int) Hashtbl.t;
  added_tokens_sorted : string list; (* sorted longest-first for matching *)
  byte_fallback : bool;
  unk_token : string option;
}

(* --------------------------------------------------------------------------
   GPT-2 byte <-> unicode mapping
   -------------------------------------------------------------------------- *)

(* The GPT-2 byte encoder maps each byte 0-255 to a Unicode code point such that
   printable bytes map to themselves, and non-printable bytes map to U+0100+. *)

let byte_to_unicode = Array.make 256 0
let unicode_to_byte : (int, int) Hashtbl.t = Hashtbl.create 256

let () =
  (* "Nice" ranges: 33..126, 161..172, 174..255 *)
  let n = ref 0 in
  for b = 0 to 255 do
    if (b >= 33 && b <= 126) || (b >= 161 && b <= 172) || (b >= 174 && b <= 255) then
      byte_to_unicode.(b) <- b
    else begin
      byte_to_unicode.(b) <- 256 + !n;
      incr n
    end
  done;
  (* Build reverse map *)
  for b = 0 to 255 do
    Hashtbl.replace unicode_to_byte byte_to_unicode.(b) b
  done

(* Encode a byte string into a string of mapped Unicode characters (UTF-8 encoded). *)
let encode_bytes_to_unicode s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c ->
    let cp = byte_to_unicode.(Char.code c) in
    (* Encode code point as UTF-8 *)
    if cp < 0x80 then
      Buffer.add_char buf (Char.chr cp)
    else if cp < 0x800 then begin
      Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
    end else begin
      Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
    end
  ) s;
  Buffer.contents buf

(* Decode a string of mapped Unicode characters back into raw bytes. *)
let decode_unicode_to_bytes s =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let i = ref 0 in
  while !i < len do
    let b = Char.code s.[!i] in
    let cp =
      if b < 0x80 then begin
        incr i; b
      end else if b < 0xE0 then begin
        let cp = ((b land 0x1F) lsl 6) lor (Char.code s.[!i + 1] land 0x3F) in
        i := !i + 2; cp
      end else if b < 0xF0 then begin
        let cp = ((b land 0x0F) lsl 12)
                 lor ((Char.code s.[!i + 1] land 0x3F) lsl 6)
                 lor (Char.code s.[!i + 2] land 0x3F) in
        i := !i + 3; cp
      end else begin
        let cp = ((b land 0x07) lsl 18)
                 lor ((Char.code s.[!i + 1] land 0x3F) lsl 12)
                 lor ((Char.code s.[!i + 2] land 0x3F) lsl 6)
                 lor (Char.code s.[!i + 3] land 0x3F) in
        i := !i + 4; cp
      end
    in
    match Hashtbl.find_opt unicode_to_byte cp with
    | Some byte_val -> Buffer.add_char buf (Char.chr byte_val)
    | None ->
      (* Not a mapped byte — pass through as UTF-8 *)
      if cp < 0x80 then
        Buffer.add_char buf (Char.chr cp)
      else if cp < 0x800 then begin
        Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
      end else if cp < 0x10000 then begin
        Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
      end else begin
        Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
        Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
        Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
      end
  done;
  Buffer.contents buf

(* Split a UTF-8 string into individual "characters" (Unicode code points as
   UTF-8 encoded strings). *)
let utf8_chars s =
  let len = String.length s in
  let acc = ref [] in
  let i = ref 0 in
  while !i < len do
    let b = Char.code s.[!i] in
    let char_len =
      if b < 0x80 then 1
      else if b < 0xE0 then 2
      else if b < 0xF0 then 3
      else 4
    in
    acc := String.sub s !i char_len :: !acc;
    i := !i + char_len
  done;
  List.rev !acc

(* --------------------------------------------------------------------------
   GPT-2 pre-tokenization regex
   -------------------------------------------------------------------------- *)

let gpt2_regex =
  Pcre.regexp ~flags:[`UTF8]
    "'(?:[sdmt]|ll|ve|re)| ?\\p{L}+| ?\\p{N}+| ?[^\\s\\p{L}\\p{N}]+|\\s+(?!\\S)|\\s+"

(* --------------------------------------------------------------------------
   Pre-tokenization
   -------------------------------------------------------------------------- *)

let regex_find_all rex s =
  let acc = ref [] in
  (try
     let substrings = ref (Pcre.exec_all ~rex s) in
     Array.iter (fun m ->
       acc := Pcre.get_substring m 0 :: !acc
     ) !substrings
   with Not_found -> ());
  List.rev !acc

let split_digits s =
  (* Split a string so that each digit is its own chunk, non-digit sequences
     are kept together. *)
  let len = String.length s in
  if len = 0 then []
  else begin
    let acc = ref [] in
    let buf = Buffer.create 16 in
    for i = 0 to len - 1 do
      let c = s.[i] in
      if c >= '0' && c <= '9' then begin
        if Buffer.length buf > 0 then begin
          acc := Buffer.contents buf :: !acc;
          Buffer.clear buf
        end;
        acc := String.make 1 c :: !acc
      end else
        Buffer.add_char buf c
    done;
    if Buffer.length buf > 0 then
      acc := Buffer.contents buf :: !acc;
    List.rev !acc
  end

let metaspace_process ~replacement ~prepend_scheme chunks =
  (* Replace spaces with the replacement character, optionally prepend. *)
  let repl_char = replacement in
  List.mapi (fun i chunk ->
    (* Replace all spaces with the replacement string *)
    let replaced =
      let buf = Buffer.create (String.length chunk * 2) in
      String.iter (fun c ->
        if c = ' ' then Buffer.add_string buf repl_char
        else Buffer.add_char buf c
      ) chunk;
      Buffer.contents buf
    in
    match prepend_scheme with
    | "always" -> repl_char ^ replaced
    | "first" -> if i = 0 then repl_char ^ replaced else replaced
    | "never" | _ -> replaced
  ) chunks

let rec apply_pre_tokenizer pt s =
  match pt with
  | Byte_level { use_regex; add_prefix_space } ->
    let s = if add_prefix_space && String.length s > 0 && s.[0] <> ' '
            then " " ^ s else s in
    let chunks = if use_regex then regex_find_all gpt2_regex s else [s] in
    List.map encode_bytes_to_unicode chunks
  | Digits { individual_digits } ->
    if individual_digits then split_digits s
    else [s]
  | Split { pattern; behavior; invert } ->
    (* The Split pre-tokenizer splits text based on a regex pattern.
       - behavior "Removed": matched segments are discarded (used as delimiters)
       - behavior "Isolated": matched segments become their own tokens,
         non-matching segments also become tokens
       - behavior "MergedWithPrevious"/"MergedWithNext"/"Contiguous": other strategies
       - invert: when true, swaps the roles of matched/unmatched segments *)
    if String.length s = 0 then []
    else begin
      (* Find all matches with their positions *)
      let matches = ref [] in
      (try
         let subs = Pcre.exec_all ~rex:pattern s in
         Array.iter (fun m ->
           let (start, stop) = Pcre.get_substring_ofs m 0 in
           matches := (start, stop) :: !matches
         ) subs
       with Not_found -> ());
      let matches = List.rev !matches in

      (* Build list of (substring, is_match) segments *)
      let segments = ref [] in
      let pos = ref 0 in
      List.iter (fun (start, stop) ->
        if !pos < start then
          segments := (String.sub s !pos (start - !pos), false) :: !segments;
        segments := (String.sub s start (stop - start), true) :: !segments;
        pos := stop
      ) matches;
      if !pos < String.length s then
        segments := (String.sub s !pos (String.length s - !pos), false) :: !segments;
      let segments = List.rev !segments in

      (* Apply invert: swap matched/unmatched roles *)
      let segments = if invert then
        List.map (fun (text, is_match) -> (text, not is_match)) segments
      else segments
      in

      (* Apply behavior *)
      match behavior with
      | "Removed" ->
        (* Keep only non-matching segments *)
        List.filter_map (fun (text, is_match) ->
          if is_match then None
          else if String.length text > 0 then Some text
          else None
        ) segments
      | "Isolated" ->
        (* Keep all non-empty segments *)
        List.filter_map (fun (text, _) ->
          if String.length text > 0 then Some text else None
        ) segments
      | "MergedWithPrevious" ->
        (* Merge matched segments with the preceding non-matched segment *)
        let rec merge_prev = function
          | [] -> []
          | [(text, _)] -> if String.length text > 0 then [text] else []
          | (t1, m1) :: (t2, m2) :: rest ->
            if m2 then merge_prev ((t1 ^ t2, m1) :: rest)
            else begin
              let hd = if String.length t1 > 0 then [t1] else [] in
              hd @ merge_prev ((t2, m2) :: rest)
            end
        in
        merge_prev segments
      | "MergedWithNext" ->
        (* Merge matched segments with the following non-matched segment *)
        let rec merge_next = function
          | [] -> []
          | [(text, _)] -> if String.length text > 0 then [text] else []
          | (t1, m1) :: (t2, m2) :: rest ->
            if m1 then merge_next ((t1 ^ t2, m2) :: rest)
            else begin
              let hd = if String.length t1 > 0 then [t1] else [] in
              hd @ merge_next ((t2, m2) :: rest)
            end
        in
        merge_next segments
      | "Contiguous" ->
        (* Keep contiguous matching segments merged, contiguous non-matching merged *)
        List.filter_map (fun (text, _) ->
          if String.length text > 0 then Some text else None
        ) segments
      | other ->
        failwith (Printf.sprintf "Unsupported Split behavior: %s" other)
    end
  | Metaspace { replacement; prepend_scheme } ->
    metaspace_process ~replacement ~prepend_scheme [s]
  | Pre_sequence pres ->
    (* Apply each pre-tokenizer in sequence; each processes each chunk *)
    List.fold_left (fun chunks pt' ->
      List.concat_map (apply_pre_tokenizer pt') chunks
    ) [s] pres

(* --------------------------------------------------------------------------
   Core BPE merge algorithm
   -------------------------------------------------------------------------- *)

(* Get all adjacent pairs in a token list *)
let get_pairs tokens =
  let len = Array.length tokens in
  if len < 2 then []
  else begin
    let pairs = ref [] in
    for i = 0 to len - 2 do
      pairs := (tokens.(i), tokens.(i + 1)) :: !pairs
    done;
    !pairs
  end

(* Apply BPE merges to a list of tokens *)
let bpe_merge merges tokens =
  if Array.length tokens <= 1 then tokens
  else begin
    let word = ref tokens in
    let continue = ref true in
    while !continue do
      let pairs = get_pairs !word in
      (* Find the pair with the lowest merge rank *)
      let best_pair = ref None in
      let best_rank = ref max_int in
      List.iter (fun pair ->
        match Hashtbl.find_opt merges pair with
        | Some rank when rank < !best_rank ->
          best_rank := rank;
          best_pair := Some pair
        | _ -> ()
      ) pairs;
      match !best_pair with
      | None -> continue := false
      | Some (first, second) ->
        let merged = first ^ second in
        let old_word = !word in
        let new_tokens = ref [] in
        let i = ref 0 in
        let len = Array.length old_word in
        while !i < len do
          if !i < len - 1 && old_word.(!i) = first && old_word.(!i + 1) = second then begin
            new_tokens := merged :: !new_tokens;
            i := !i + 2
          end else begin
            new_tokens := old_word.(!i) :: !new_tokens;
            incr i
          end
        done;
        let new_arr = Array.of_list (List.rev !new_tokens) in
        if Array.length new_arr = Array.length old_word then
          continue := false  (* no merges happened *)
        else begin
          word := new_arr;
          if Array.length new_arr <= 1 then continue := false
        end
    done;
    !word
  end

(* --------------------------------------------------------------------------
   Normalizer
   -------------------------------------------------------------------------- *)

let rec apply_normalizer norm s =
  match norm with
  | No_normalizer -> s
  | Prepend prefix -> prefix ^ s
  | Replace { pattern; content } ->
    Pcre.replace ~rex:pattern ~templ:content s
  | NFC -> Uunf_string.normalize_utf_8 `NFC s
  | NFKC -> Uunf_string.normalize_utf_8 `NFKC s
  | Norm_sequence norms ->
    List.fold_left (fun s' n -> apply_normalizer n s') s norms

(* --------------------------------------------------------------------------
   Decoder
   -------------------------------------------------------------------------- *)

let decode_byte_fallback_token token =
  (* Check if token matches <0xHH> pattern *)
  let len = String.length token in
  if len = 6 && String.sub token 0 3 = "<0x" && token.[5] = '>' then
    try
      let hex = String.sub token 3 2 in
      let byte_val = int_of_string ("0x" ^ hex) in
      Some (String.make 1 (Char.chr byte_val))
    with _ -> None
  else None

let rec apply_decoder dec s =
  match dec with
  | Byte_level_decoder ->
    decode_unicode_to_bytes s
  | Metaspace_decoder { replacement; prepend_scheme = _ } ->
    (* Replace the metaspace character back with spaces, remove leading if prepended *)
    let result = ref "" in
    let repl_len = String.length replacement in
    let s_len = String.length s in
    let i = ref 0 in
    while !i < s_len do
      if !i + repl_len <= s_len && String.sub s !i repl_len = replacement then begin
        result := !result ^ " ";
        i := !i + repl_len
      end else begin
        result := !result ^ String.make 1 s.[!i];
        incr i
      end
    done;
    (* Remove leading space if it was added by prepend *)
    let r = !result in
    if String.length r > 0 && r.[0] = ' ' then String.sub r 1 (String.length r - 1)
    else r
  | Replace_decoder { pattern; content } ->
    Pcre.replace ~rex:pattern ~templ:content s
  | Strip_decoder { content; start; stop } ->
    (* Strip up to `start` occurrences of `content` from the beginning
       and up to `stop` occurrences from the end of the string. *)
    let content_len = String.length content in
    if content_len = 0 then s
    else begin
      let s_len = String.length s in
      (* Strip from start *)
      let left = ref 0 in
      let count = ref 0 in
      while !count < start && !left + content_len <= s_len
            && String.sub s !left content_len = content do
        left := !left + content_len;
        incr count
      done;
      (* Strip from end *)
      let right = ref s_len in
      count := 0;
      while !count < stop && !right - content_len >= !left
            && String.sub s (!right - content_len) content_len = content do
        right := !right - content_len;
        incr count
      done;
      if !left >= !right then ""
      else String.sub s !left (!right - !left)
    end
  | Fuse_decoder -> s  (* Fuse does nothing in our concatenation-based decode *)
  | Byte_fallback_decoder -> s  (* Handled at token level, not string level *)
  | Decoder_sequence decs ->
    List.fold_left (fun s' d -> apply_decoder d s') s decs

(* --------------------------------------------------------------------------
   JSON parsing helpers
   -------------------------------------------------------------------------- *)

let member key = function
  | `Assoc l -> (try List.assoc key l with Not_found -> `Null)
  | _ -> `Null

let to_string_opt = function
  | `String s -> Some s
  | _ -> None

let to_string = function
  | `String s -> s
  | j -> failwith (Printf.sprintf "Expected JSON string, got: %s" (Yojson.Safe.to_string j))

let to_int = function
  | `Int i -> i
  | `Intlit s -> int_of_string s
  | j -> failwith (Printf.sprintf "Expected JSON int, got: %s" (Yojson.Safe.to_string j))

let to_bool_default def = function
  | `Bool b -> b
  | `Null -> def
  | _ -> def

let to_list = function
  | `List l -> l
  | `Null -> []
  | j -> failwith (Printf.sprintf "Expected JSON list, got: %s" (Yojson.Safe.to_string j))

let to_assoc = function
  | `Assoc l -> l
  | j -> failwith (Printf.sprintf "Expected JSON object, got: %s" (Yojson.Safe.to_string j))

(* --------------------------------------------------------------------------
   tokenizer.json parser
   -------------------------------------------------------------------------- *)

let rec parse_pre_tokenizer json =
  let typ = json |> member "type" |> to_string in
  match typ with
  | "ByteLevel" ->
    let add_prefix_space = json |> member "add_prefix_space" |> to_bool_default false in
    let use_regex = json |> member "use_regex" |> to_bool_default true in
    Byte_level { add_prefix_space; use_regex }
  | "Digits" ->
    let individual_digits = json |> member "individual_digits" |> to_bool_default false in
    Digits { individual_digits }
  | "Sequence" ->
    let pretokenizers = json |> member "pretokenizers" |> to_list in
    Pre_sequence (List.map parse_pre_tokenizer pretokenizers)
  | "Split" ->
    let pat_json = json |> member "pattern" in
    let pattern_str = (match pat_json with
      | `Assoc _ ->
        (* HuggingFace Split patterns can be {"Regex": "..."} or {"String": "..."} *)
        (match member "String" pat_json |> to_string_opt with
         | Some s -> Pcre.quote s  (* literal string pattern — escape for regex *)
         | None -> member "Regex" pat_json |> to_string)
      | _ -> to_string pat_json) in
    let behavior = json |> member "behavior" |> to_string in
    let invert = json |> member "invert" |> to_bool_default false in
    Split { pattern = Pcre.regexp ~flags:[`UTF8] pattern_str; behavior; invert }
  | "Metaspace" ->
    let replacement =
      match json |> member "replacement" |> to_string_opt with
      | Some s -> s
      | None -> "\xe2\x96\x81" (* U+2581 LOWER ONE EIGHTH BLOCK = ▁ *)
    in
    let prepend_scheme =
      match json |> member "prepend_scheme" |> to_string_opt with
      | Some s -> s
      | None ->
        (* Fall back to add_prefix_space for older format *)
        if json |> member "add_prefix_space" |> to_bool_default true then "always"
        else "never"
    in
    Metaspace { replacement; prepend_scheme }
  | other ->
    failwith (Printf.sprintf "Unsupported pre_tokenizer type: %s" other)

let rec parse_normalizer json =
  match json with
  | `Null -> No_normalizer
  | _ ->
    let typ = json |> member "type" |> to_string in
    match typ with
    | "Prepend" ->
      let prepend = json |> member "prepend" |> to_string in
      Prepend prepend
    | "Replace" ->
      let pat_json = json |> member "pattern" in
      let pattern_str = (match pat_json with
        | `Assoc _ ->
          (match member "String" pat_json |> to_string_opt with
           | Some s -> Pcre.quote s
           | None -> member "Regex" pat_json |> to_string)
        | _ -> Pcre.quote (to_string pat_json)) in
      let content = json |> member "content" |> to_string in
      Replace { pattern = Pcre.regexp ~flags:[`UTF8] pattern_str; content }
    | "Sequence" ->
      let normalizers = json |> member "normalizers" |> to_list in
      Norm_sequence (List.map parse_normalizer normalizers)
    | "NFC" -> NFC
    | "NFKC" -> NFKC
    | other ->
      failwith (Printf.sprintf "Unsupported normalizer type: %s" other)

let rec parse_decoder json =
  match json with
  | `Null -> Byte_level_decoder
  | _ ->
    let typ = json |> member "type" |> to_string in
    match typ with
    | "ByteLevel" -> Byte_level_decoder
    | "Metaspace" ->
      let replacement =
        match json |> member "replacement" |> to_string_opt with
        | Some s -> s
        | None -> "\xe2\x96\x81"
      in
      let prepend_scheme =
        match json |> member "prepend_scheme" |> to_string_opt with
        | Some s -> s
        | None ->
          if json |> member "add_prefix_space" |> to_bool_default true then "always"
          else "never"
      in
      Metaspace_decoder { replacement; prepend_scheme }
    | "Replace" ->
      let pat_json = json |> member "pattern" in
      let pattern_str = (match pat_json with
        | `Assoc _ ->
          (match member "String" pat_json |> to_string_opt with
           | Some s -> Pcre.quote s
           | None -> member "Regex" pat_json |> to_string)
        | _ -> Pcre.quote (to_string pat_json)) in
      let content = json |> member "content" |> to_string in
      Replace_decoder { pattern = Pcre.regexp ~flags:[`UTF8] pattern_str; content }
    | "Strip" ->
      let content = match json |> member "content" |> to_string_opt with
        | Some s -> s | None -> " " in
      let start = match json |> member "start" with
        | `Int i -> i | _ -> 0 in
      let stop = match json |> member "stop" with
        | `Int i -> i | _ -> 0 in
      Strip_decoder { content; start; stop }
    | "Fuse" -> Fuse_decoder
    | "ByteFallback" -> Byte_fallback_decoder
    | "Sequence" ->
      let decoders = json |> member "decoders" |> to_list in
      Decoder_sequence (List.map parse_decoder decoders)
    | other ->
      failwith (Printf.sprintf "Unsupported decoder type: %s" other)

(* Split a merge string "tok_a tok_b" on the FIRST space.
   This handles multi-space tokens correctly (e.g., "a  b" splits to ("a", " b")
   would be wrong; but merge strings in tokenizer.json are always "X Y"). *)
let split_merge_string s =
  match String.index_opt s ' ' with
  | Some idx ->
    (String.sub s 0 idx, String.sub s (idx + 1) (String.length s - idx - 1))
  | None -> failwith (Printf.sprintf "Invalid merge string (no space): %s" s)

let load path =
  let json = Yojson.Safe.from_file path in

  (* Parse model *)
  let model = json |> member "model" in
  let vocab_json = model |> member "vocab" |> to_assoc in
  let merges_json = model |> member "merges" |> to_list in
  let byte_fallback = model |> member "byte_fallback" |> to_bool_default false in
  let unk_token = model |> member "unk_token" |> to_string_opt in

  (* Build vocab tables *)
  let vocab_size = List.length vocab_json in
  let vocab = Hashtbl.create vocab_size in
  let id_to_token = Hashtbl.create vocab_size in
  List.iter (fun (token, id_json) ->
    let id = to_int id_json in
    Hashtbl.replace vocab token id;
    Hashtbl.replace id_to_token id token
  ) vocab_json;

  (* Build merge table *)
  let merges = Hashtbl.create (List.length merges_json) in
  List.iteri (fun rank merge_json ->
    let merge_str = to_string merge_json in
    let pair = split_merge_string merge_str in
    Hashtbl.replace merges pair rank
  ) merges_json;

  (* Parse pre_tokenizer *)
  let pre_tokenizer =
    match json |> member "pre_tokenizer" with
    | `Null -> Byte_level { add_prefix_space = false; use_regex = true }
    | pt -> parse_pre_tokenizer pt
  in

  (* Parse normalizer *)
  let normalizer = parse_normalizer (json |> member "normalizer") in

  (* Parse decoder *)
  let decoder_config = parse_decoder (json |> member "decoder") in

  (* Parse added tokens *)
  let added_tokens_json = json |> member "added_tokens" |> to_list in
  let added_tokens = Hashtbl.create 16 in
  List.iter (fun at ->
    let content = at |> member "content" |> to_string in
    let id = at |> member "id" |> to_int in
    Hashtbl.replace added_tokens content id;
    (* Also ensure these are in the vocab tables *)
    if not (Hashtbl.mem vocab content) then begin
      Hashtbl.replace vocab content id;
      Hashtbl.replace id_to_token id content
    end
  ) added_tokens_json;

  (* Sort added tokens longest-first for matching *)
  let added_tokens_sorted =
    Hashtbl.fold (fun content _ acc -> content :: acc) added_tokens []
    |> List.sort (fun a b -> compare (String.length b) (String.length a))
  in

  {
    vocab; id_to_token; merges; normalizer; pre_tokenizer;
    decoder_config; added_tokens; added_tokens_sorted;
    byte_fallback; unk_token;
  }

(* --------------------------------------------------------------------------
   from_pretrained
   -------------------------------------------------------------------------- *)

let sanitize_model_id model_id =
  String.map (fun c -> if c = '/' then '-' else c) model_id

let from_pretrained ?auth_token model_id =
  let url = Printf.sprintf "https://huggingface.co/%s/resolve/main/tokenizer.json" model_id in
  let cache_dir = Dataset_utils.get_cache_dir "tokenizers" in
  let sanitized = sanitize_model_id model_id in
  let dest_dir = cache_dir ^ sanitized in
  let dest_path = Filename.concat dest_dir "tokenizer.json" in

  if not (Sys.file_exists dest_path) then begin
    Dataset_utils.mkdir_p dest_dir;
    let token = match auth_token with
      | Some t -> Some t
      | None -> try Some (Sys.getenv "HF_TOKEN") with Not_found -> None
    in
    match token with
    | Some t ->
      Dataset_utils.download_file_with_headers
        ~headers:[Printf.sprintf "Authorization: Bearer %s" t]
        url dest_path
    | None ->
      Dataset_utils.download_file url dest_path
  end else
    Printf.printf "Found cached tokenizer %s.\n%!" dest_path;

  load dest_path

(* --------------------------------------------------------------------------
   Encode
   -------------------------------------------------------------------------- *)

(* Split input text on added tokens, returning a list of (text, is_special) *)
let split_on_added_tokens added_tokens_sorted s =
  if List.length added_tokens_sorted = 0 || String.length s = 0 then
    [(s, false)]
  else begin
    let results = ref [] in
    let remaining = ref s in
    while String.length !remaining > 0 do
      (* Find the earliest occurrence of any added token *)
      let best_pos = ref (String.length !remaining) in
      let best_token = ref "" in
      List.iter (fun token ->
        (* Search for this token in remaining *)
        let token_len = String.length token in
        let rem = !remaining in
        let rem_len = String.length rem in
        let found = ref false in
        let i = ref 0 in
        while !i <= rem_len - token_len && not !found do
          if String.sub rem !i token_len = token then begin
            if !i < !best_pos then begin
              best_pos := !i;
              best_token := token
            end;
            found := true
          end;
          incr i
        done
      ) added_tokens_sorted;
      if !best_pos = String.length !remaining then begin
        (* No added token found — rest is regular text *)
        results := (!remaining, false) :: !results;
        remaining := ""
      end else begin
        (* Found an added token *)
        if !best_pos > 0 then
          results := (String.sub !remaining 0 !best_pos, false) :: !results;
        results := (!best_token, true) :: !results;
        let after = !best_pos + String.length !best_token in
        remaining := String.sub !remaining after (String.length !remaining - after)
      end
    done;
    List.rev !results
  end

let encode t s =
  if String.length s = 0 then [||]
  else begin
    (* 1. Apply normalizer *)
    let s = apply_normalizer t.normalizer s in

    (* 2. Split on added tokens *)
    let segments = split_on_added_tokens t.added_tokens_sorted s in

    (* 3. Process each segment *)
    let all_ids = ref [] in
    List.iter (fun (text, is_special) ->
      if is_special then begin
        match Hashtbl.find_opt t.added_tokens text with
        | Some id -> all_ids := id :: !all_ids
        | None -> failwith (Printf.sprintf "Added token not found: %s" text)
      end else if String.length text > 0 then begin
        (* Apply pre-tokenizer *)
        let chunks = apply_pre_tokenizer t.pre_tokenizer text in
        List.iter (fun chunk ->
          if String.length chunk > 0 then begin
            (* Split chunk into individual UTF-8 characters *)
            let chars = utf8_chars chunk in
            let tokens = Array.of_list chars in
            (* Apply BPE merges *)
            let merged = bpe_merge t.merges tokens in
            (* Look up token IDs *)
            Array.iter (fun token ->
              match Hashtbl.find_opt t.vocab token with
              | Some id -> all_ids := id :: !all_ids
              | None ->
                match t.unk_token with
                | Some unk ->
                  (match Hashtbl.find_opt t.vocab unk with
                   | Some id -> all_ids := id :: !all_ids
                   | None -> failwith (Printf.sprintf "Unknown token and unk_token '%s' not in vocab" unk))
                | None ->
                  if t.byte_fallback then begin
                    (* Encode each byte as a byte fallback token *)
                    String.iter (fun c ->
                      let hex_token = Printf.sprintf "<0x%02X>" (Char.code c) in
                      match Hashtbl.find_opt t.vocab hex_token with
                      | Some id -> all_ids := id :: !all_ids
                      | None -> failwith (Printf.sprintf "Byte fallback token %s not in vocab" hex_token)
                    ) token
                  end else
                    failwith (Printf.sprintf "Token not in vocabulary: %s" token)
            ) merged
          end
        ) chunks
      end
    ) segments;

    Array.of_list (List.rev !all_ids)
  end

(* --------------------------------------------------------------------------
   Decode
   -------------------------------------------------------------------------- *)

let decode t ids =
  if Array.length ids = 0 then ""
  else begin
    let buf = Buffer.create 256 in
    Array.iter (fun id ->
      match Hashtbl.find_opt t.id_to_token id with
      | Some token ->
        if t.byte_fallback then begin
          match decode_byte_fallback_token token with
          | Some byte_str -> Buffer.add_string buf byte_str
          | None -> Buffer.add_string buf token
        end else
          Buffer.add_string buf token
      | None ->
        failwith (Printf.sprintf "Token ID %d not in vocabulary" id)
    ) ids;
    let s = Buffer.contents buf in
    apply_decoder t.decoder_config s
  end

(* --------------------------------------------------------------------------
   Public helpers
   -------------------------------------------------------------------------- *)

let vocab_size t = Hashtbl.length t.vocab

let token_to_id t token = Hashtbl.find_opt t.vocab token

let id_to_token t id = Hashtbl.find_opt t.id_to_token id
