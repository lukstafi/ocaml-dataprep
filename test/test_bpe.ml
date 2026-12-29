(* test_bpe.ml — Tests for the BPE tokenizer module.
   Default tests are fully offline using a checked-in tiny tokenizer fixture.
   Real-model reference tests require cached tokenizer files and are guarded
   behind RUN_INTEGRATION_TESTS=1. *)

let tests_passed = ref 0
let tests_failed = ref 0
let tests_skipped = ref 0

let assert_eq ~name ~expected ~actual =
  if expected = actual then begin
    incr tests_passed;
    Printf.printf "  PASS: %s\n%!" name
  end else begin
    incr tests_failed;
    Printf.printf "  FAIL: %s\n%!" name;
    Printf.printf "    expected: [%s]\n"
      (String.concat "; " (List.map string_of_int (Array.to_list expected)));
    Printf.printf "    actual:   [%s]\n"
      (String.concat "; " (List.map string_of_int (Array.to_list actual)))
  end

let assert_str_eq ~name ~expected ~actual =
  if expected = actual then begin
    incr tests_passed;
    Printf.printf "  PASS: %s\n%!" name
  end else begin
    incr tests_failed;
    Printf.printf "  FAIL: %s\n%!" name;
    Printf.printf "    expected: %S\n" expected;
    Printf.printf "    actual:   %S\n" actual
  end

let assert_int_eq ~name ~expected ~actual =
  if expected = actual then begin
    incr tests_passed;
    Printf.printf "  PASS: %s\n%!" name
  end else begin
    incr tests_failed;
    Printf.printf "  FAIL: %s\n%!" name;
    Printf.printf "    expected: %d\n" expected;
    Printf.printf "    actual:   %d\n" actual
  end

let assert_true ~name cond =
  if cond then begin
    incr tests_passed;
    Printf.printf "  PASS: %s\n%!" name
  end else begin
    incr tests_failed;
    Printf.printf "  FAIL: %s\n%!" name
  end

(* --------------------------------------------------------------------------
   Locate the test fixtures directory
   -------------------------------------------------------------------------- *)

let fixtures_dir =
  (* Try common locations relative to where the test binary runs.
     Dune may run tests from the project root or from _build/default/test/. *)
  let candidates = [
    "test/fixtures";
    "../test/fixtures";
    "../../test/fixtures";
    "fixtures";
    "../fixtures";
  ] in
  match List.find_opt (fun d -> Sys.file_exists d && Sys.is_directory d) candidates with
  | Some d -> d
  | None ->
    (* Last resort: use DUNE_SOURCEROOT if available *)
    (try Filename.concat (Filename.concat (Sys.getenv "DUNE_SOURCEROOT") "test") "fixtures"
     with Not_found -> "test/fixtures")

let fixture path = Filename.concat fixtures_dir path

(* --------------------------------------------------------------------------
   1. OFFLINE UNIT TESTS — tiny hand-crafted tokenizer, always run
   -------------------------------------------------------------------------- *)

let test_tiny_tokenizer () =
  Printf.printf "\n=== Tiny Tokenizer Unit Tests (offline) ===\n%!";
  let tok = Dataprep.Bpe.load (fixture "tiny_tokenizer.json") in

  (* Vocab includes 213 base tokens + 12 merged + 1 added = 225 total *)
  let vs = Dataprep.Bpe.vocab_size tok in
  Printf.printf "  tiny vocab_size = %d\n%!" vs;
  assert_true ~name:"tiny vocab_size > 200" (vs > 200);

  (* "hello" should merge: h,e -> he; l,l -> ll; he,l -> hel; hel,l -> hell;
     hell,o -> hello  =>  single token "hello" (id 221) *)
  assert_eq ~name:"encode \"hello\"" ~expected:[| 221 |]
    ~actual:(Dataprep.Bpe.encode tok "hello");

  (* " world" -> Ġ,w -> Ġw; Ġw,o -> Ġwo; Ġwo,r -> Ġwor; Ġwor,ld -> Ġworld
     => single token "Ġworld" (id 224) *)
  assert_eq ~name:"encode \" world\"" ~expected:[| 224 |]
    ~actual:(Dataprep.Bpe.encode tok " world");

  (* "hello world" pre-tokenizes into ["hello", "Ġworld"] *)
  assert_eq ~name:"encode \"hello world\"" ~expected:[| 221; 224 |]
    ~actual:(Dataprep.Bpe.encode tok "hello world");

  (* Roundtrip *)
  let test_strings = ["hello"; " world"; "hello world"; "a"; "!"] in
  List.iter (fun s ->
    let ids = Dataprep.Bpe.encode tok s in
    let decoded = Dataprep.Bpe.decode tok ids in
    assert_str_eq ~name:(Printf.sprintf "roundtrip %S" s) ~expected:s ~actual:decoded
  ) test_strings;

  (* Empty string *)
  assert_eq ~name:"encode \"\"" ~expected:[||] ~actual:(Dataprep.Bpe.encode tok "");
  assert_str_eq ~name:"decode [||]" ~expected:"" ~actual:(Dataprep.Bpe.decode tok [||]);

  (* Token lookup *)
  assert_true ~name:"token_to_id \"hello\"" (Dataprep.Bpe.token_to_id tok "hello" = Some 221);
  assert_true ~name:"id_to_token 221" (Dataprep.Bpe.id_to_token tok 221 = Some "hello");
  assert_true ~name:"token_to_id nonexistent" (Dataprep.Bpe.token_to_id tok "NONEXISTENT" = None);
  assert_true ~name:"id_to_token -1" (Dataprep.Bpe.id_to_token tok (-1) = None);

  (* Added token is in vocab *)
  assert_true ~name:"special token in vocab"
    (Dataprep.Bpe.token_to_id tok "<|endoftext|>" = Some 0)

(* The same tokenizer with its merges written as pairs, as in the file of Qwen 3. *)
let test_merge_pairs () =
  Printf.printf "\n=== Merges as Pairs (offline) ===\n%!";
  let pair = function
    | `String s -> `List (List.map (fun part -> `String part) (String.split_on_char ' ' s))
    | other -> other
  in
  let rec rewrite = function
    | `Assoc fields ->
      `Assoc (List.map (function
        | "merges", `List merges -> ("merges", `List (List.map pair merges))
        | k, v -> (k, rewrite v)
      ) fields)
    | other -> other
  in
  let json = rewrite (Yojson.Safe.from_file (fixture "tiny_tokenizer.json")) in
  let tmp_path = Filename.temp_file "bpe_test_pairs_" ".json" in
  Yojson.Safe.to_file tmp_path json;
  let tok =
    Fun.protect ~finally:(fun () -> Sys.remove tmp_path) (fun () -> Dataprep.Bpe.load tmp_path)
  in
  assert_eq ~name:"merge pairs: encode \"hello world\"" ~expected:[| 221; 224 |]
    ~actual:(Dataprep.Bpe.encode tok "hello world")

(* --------------------------------------------------------------------------
   2. NFC NORMALIZATION TESTS — offline, exercises the uunf integration
   -------------------------------------------------------------------------- *)

let test_nfc_normalization () =
  Printf.printf "\n=== NFC Normalization Tests (offline) ===\n%!";
  (* Create a tokenizer fixture with NFC normalizer by loading and modifying JSON *)
  let tiny_path = fixture "tiny_tokenizer.json" in
  let json = Yojson.Safe.from_file tiny_path in
  (* Inject NFC normalizer *)
  let json = match json with
    | `Assoc fields ->
      `Assoc (List.map (fun (k, v) ->
        if k = "normalizer" then (k, `Assoc [("type", `String "NFC")])
        else (k, v)
      ) fields)
    | other -> other
  in
  (* Write to a temp file *)
  let tmp_path = Filename.temp_file "bpe_test_nfc_" ".json" in
  let oc = open_out tmp_path in
  output_string oc (Yojson.Safe.to_string json);
  close_out oc;
  let tok = Dataprep.Bpe.load tmp_path in
  Sys.remove tmp_path;

  (* NFC normalization: "e\u0301" (e + combining acute) should normalize to "é" (U+00E9) *)
  (* Both forms should produce the same encoding *)
  let composed = "caf\xc3\xa9" in (* café with precomposed é *)
  let decomposed = "cafe\xcc\x81" in (* café with e + combining acute accent *)
  let ids_composed = Dataprep.Bpe.encode tok composed in
  let ids_decomposed = Dataprep.Bpe.encode tok decomposed in
  assert_eq ~name:"NFC: composed and decomposed produce same IDs"
    ~expected:ids_composed ~actual:ids_decomposed;

  (* Roundtrip for the composed form *)
  let decoded = Dataprep.Bpe.decode tok ids_composed in
  assert_str_eq ~name:"NFC roundtrip (composed)"
    ~expected:composed ~actual:decoded

(* --------------------------------------------------------------------------
   3. UTF-8 BYTE ROUNDTRIP — all 256 byte values and unmapped codepoint path
   -------------------------------------------------------------------------- *)

(* Build a full 256-token GPT-2 byte-level tokenizer in memory.
   The tiny fixture only covers bytes 0x00-0x81 for non-nice bytes; this one
   has all 256, enabling roundtrip tests for 3- and 4-byte UTF-8 input strings. *)
let make_full_byte_tokenizer () =
  let byte_to_unicode = Array.make 256 0 in
  let n = ref 0 in
  for b = 0 to 255 do
    if (b >= 33 && b <= 126) || (b >= 161 && b <= 172) || (b >= 174 && b <= 255) then
      byte_to_unicode.(b) <- b
    else begin
      byte_to_unicode.(b) <- 256 + !n;
      incr n
    end
  done;
  let vocab_pairs = Array.to_list (Array.init 256 (fun b ->
    let cp = byte_to_unicode.(b) in
    let buf = Buffer.create 4 in
    Uutf.Buffer.add_utf_8 buf (Uchar.of_int cp);
    (Buffer.contents buf, `Int b)
  )) in
  let json_str = Yojson.Safe.to_string (`Assoc [
    ("version", `String "1.0");
    ("model", `Assoc [
      ("type", `String "BPE");
      ("vocab", `Assoc vocab_pairs);
      ("merges", `List []);
      ("byte_fallback", `Bool false);
    ]);
    ("added_tokens", `List []);
    ("normalizer", `Null);
    ("pre_tokenizer", `Assoc [
      ("type", `String "ByteLevel");
      ("add_prefix_space", `Bool false);
      ("use_regex", `Bool false);
    ]);
    ("decoder", `Assoc [("type", `String "ByteLevel")]);
  ]) in
  let tmp = Filename.temp_file "bpe_test_rt256_" ".json" in
  let oc = open_out tmp in output_string oc json_str; close_out oc;
  let tok = Dataprep.Bpe.load tmp in
  Sys.remove tmp;
  tok

let test_byte_level_utf8_roundtrip () =
  Printf.printf "\n=== Byte-level UTF-8 roundtrip (all 256 byte tokens) ===\n%!";
  let tok = make_full_byte_tokenizer () in
  (* encode processes each INPUT BYTE independently via byte_to_unicode, so
     a 3-byte input codepoint exercises 3 separate byte mappings through
     encode_bytes_to_unicode; decode reverses via decode_unicode_to_bytes
     (unicode_to_byte lookup path). All 256 byte values are covered. *)
  let cases = [
    ("2-byte UTF-8 input (café)", "caf\xc3\xa9");
    ("3-byte UTF-8 input (你好)", "\xe4\xbd\xa0\xe5\xa5\xbd");
    ("4-byte UTF-8 input (🎉)", "\xf0\x9f\x8e\x89");
    ("null byte", "\x00");
    ("non-nice 0x80-0x81", "\x80\x81");
    ("non-nice 0x82-0x9f", "\x82\x9e\x9f");
    ("non-nice 0xa0", "\xa0");
    ("non-nice 0xad", "\xad");
    ("all non-nice boundary bytes", "\x00\x1f\x7f\x80\x9f\xa0\xad");
  ] in
  List.iter (fun (name, s) ->
    let ids = Dataprep.Bpe.encode tok s in
    let decoded = Dataprep.Bpe.decode tok ids in
    assert_str_eq ~name ~expected:s ~actual:decoded
  ) cases

let test_decode_unmapped_codepoints () =
  Printf.printf "\n=== decode_unicode_to_bytes unmapped codepoint passthrough ===\n%!";
  (* Tokenizer with ByteLevel decoder and token strings whose codepoints are NOT
     in the GPT-2 unicode_to_byte table (codepoints > 0x0143 = 323).
     Decoding these IDs makes decode_unicode_to_bytes hit the
       `| None -> Uutf.Buffer.add_utf_8 buf u`
     branch for 3-byte (U+4F60 = 你) and 4-byte (U+1F389 = 🎉) sequences. *)
  let json_str = Yojson.Safe.to_string (`Assoc [
    ("version", `String "1.0");
    ("model", `Assoc [
      ("type", `String "BPE");
      ("vocab", `Assoc [
        ("a", `Int 0);
        ("\xe4\xbd\xa0", `Int 1);      (* 你  U+4F60  3-byte UTF-8 *)
        ("\xf0\x9f\x8e\x89", `Int 2);  (* 🎉  U+1F389 4-byte UTF-8 *)
      ]);
      ("merges", `List []);
      ("byte_fallback", `Bool false);
    ]);
    ("added_tokens", `List []);
    ("normalizer", `Null);
    ("pre_tokenizer", `Assoc [
      ("type", `String "ByteLevel");
      ("add_prefix_space", `Bool false);
      ("use_regex", `Bool false);
    ]);
    ("decoder", `Assoc [("type", `String "ByteLevel")]);
  ]) in
  let tmp = Filename.temp_file "bpe_test_unmapped_" ".json" in
  let oc = open_out tmp in output_string oc json_str; close_out oc;
  let tok = Dataprep.Bpe.load tmp in
  Sys.remove tmp;
  (* decode: id_to_token gives the raw token string; apply_decoder (ByteLevel) calls
     decode_unicode_to_bytes on it. U+4F60 and U+1F389 are absent from unicode_to_byte
     (GPT-2 maps only codepoints 33-323), so the None branch fires and
     Uutf.Buffer.add_utf_8 re-encodes them. If that branch were broken, the assertion
     would return "" or garbage instead of the original UTF-8 bytes. *)
  assert_str_eq ~name:"1-byte mapped 'a' (sanity)"
    ~expected:"a" ~actual:(Dataprep.Bpe.decode tok [| 0 |]);
  assert_str_eq ~name:"3-byte unmapped passthrough (你 U+4F60)"
    ~expected:"\xe4\xbd\xa0" ~actual:(Dataprep.Bpe.decode tok [| 1 |]);
  assert_str_eq ~name:"4-byte unmapped passthrough (🎉 U+1F389)"
    ~expected:"\xf0\x9f\x8e\x89" ~actual:(Dataprep.Bpe.decode tok [| 2 |])

(* --------------------------------------------------------------------------
   4. GPT-2 / SmolLM2 Reference Tests — require cached tokenizer files
   -------------------------------------------------------------------------- *)

let gpt2_references = [
  ("Hello, world!",  [| 15496; 11; 995; 0 |]);
  (" Hello",         [| 18435 |]);
  ("",               [| |]);
  ("  \n  ",         [| 220; 220; 198; 220; 220 |]);
  ("caf\xc3\xa9",    [| 66; 1878; 2634 |]);  (* café *)
  ("I'm can't",      [| 40; 1101; 460; 470 |]);
  ("let x = 42",     [| 1616; 2124; 796; 5433 |]);
  ("\xf0\x9f\x8e\x89", [| 8582; 236; 231 |]);  (* 🎉 *)
  ("\xe4\xbd\xa0\xe5\xa5\xbd", [| 19526; 254; 25001; 121 |]);  (* 你好 *)
  ("The quick brown fox jumps over the lazy dog.",
   [| 464; 2068; 7586; 21831; 18045; 625; 262; 16931; 3290; 13 |]);
  ("  hello  ",      [| 220; 23748; 220; 220 |]);
  ("\t\n",           [| 197; 198 |]);
  ("a",              [| 64 |]);
]

let smollm2_references = [
  ("Hello, world!",  [| 19556; 28; 905; 17 |]);
  (" Hello",         [| 38699 |]);
  ("",               [| |]);
  ("  \n  ",         [| 256; 11181 |]);
  ("I'm can't",      [| 57; 5248; 416; 982 |]);
  ("a",              [| 81 |]);
]

(* Try to load a tokenizer from cache without downloading *)
let try_load_cached model_id =
  let sanitized = String.map (fun c -> if c = '/' then '-' else c) model_id in
  (* The same platform-aware directory [Bpe.from_pretrained] downloads into (on Windows that is
     under AppData/Local, not .cache), so a download is always found here. *)
  let cache_path =
    Filename.concat
      (Filename.concat (Dataprep.Dataset_utils.get_cache_dir "tokenizers") sanitized)
      "tokenizer.json"
  in
  if Sys.file_exists cache_path then begin
    Printf.printf "  (loading from cache: %s)\n%!" cache_path;
    Some (Dataprep.Bpe.load cache_path)
  end else begin
    Printf.printf "  (not cached: %s — skipping)\n%!" cache_path;
    None
  end

let test_gpt2_cached () =
  Printf.printf "\n=== GPT-2 Reference Tests (cached) ===\n%!";
  match try_load_cached "openai-community/gpt2" with
  | None ->
    incr tests_skipped;
    Printf.printf "  SKIP: GPT-2 tokenizer not in cache\n%!"
  | Some tok ->
    assert_int_eq ~name:"gpt2 vocab_size" ~expected:50257
      ~actual:(Dataprep.Bpe.vocab_size tok);
    List.iter (fun (input, expected) ->
      let actual = Dataprep.Bpe.encode tok input in
      assert_eq ~name:(Printf.sprintf "gpt2 encode %S" input) ~expected ~actual
    ) gpt2_references;
    List.iter (fun (input, _) ->
      if String.length input > 0 then begin
        let ids = Dataprep.Bpe.encode tok input in
        let decoded = Dataprep.Bpe.decode tok ids in
        assert_str_eq ~name:(Printf.sprintf "gpt2 roundtrip %S" input)
          ~expected:input ~actual:decoded
      end
    ) gpt2_references;
    assert_true ~name:"gpt2 token_to_id '!'" (Dataprep.Bpe.token_to_id tok "!" = Some 0);
    assert_true ~name:"gpt2 id_to_token 0" (Dataprep.Bpe.id_to_token tok 0 = Some "!")

let test_smollm2_cached () =
  Printf.printf "\n=== SmolLM2 Reference Tests (cached) ===\n%!";
  match try_load_cached "HuggingFaceTB/SmolLM2-135M" with
  | None ->
    incr tests_skipped;
    Printf.printf "  SKIP: SmolLM2 tokenizer not in cache\n%!"
  | Some tok ->
    assert_int_eq ~name:"smollm2 vocab_size" ~expected:49152
      ~actual:(Dataprep.Bpe.vocab_size tok);
    List.iter (fun (input, expected) ->
      let actual = Dataprep.Bpe.encode tok input in
      assert_eq ~name:(Printf.sprintf "smollm2 encode %S" input) ~expected ~actual
    ) smollm2_references;
    List.iter (fun (input, _) ->
      if String.length input > 0 then begin
        let ids = Dataprep.Bpe.encode tok input in
        let decoded = Dataprep.Bpe.decode tok ids in
        assert_str_eq ~name:(Printf.sprintf "smollm2 roundtrip %S" input)
          ~expected:input ~actual:decoded
      end
    ) smollm2_references

(* --------------------------------------------------------------------------
   4. Integration Tests — require RUN_INTEGRATION_TESTS=1 (network access)
   -------------------------------------------------------------------------- *)

let check_large_tokenizer ~name ~min_vocab_size tok =
  Printf.printf "  %s vocab_size = %d\n%!" name (Dataprep.Bpe.vocab_size tok);
  assert_true ~name:(Printf.sprintf "%s vocab_size > %d" name min_vocab_size)
    (Dataprep.Bpe.vocab_size tok > min_vocab_size);
  List.iter (fun s ->
    let ids = Dataprep.Bpe.encode tok s in
    let decoded = Dataprep.Bpe.decode tok ids in
    assert_str_eq ~name:(Printf.sprintf "%s roundtrip %S" name s) ~expected:s ~actual:decoded
  ) ["Hello, world!"; "caf\xc3\xa9"; "The quick brown fox"; "a"]

(* Without a token, the refusal of the server is the expected answer, and all that can be tested.
   Any other failure, and any failure with a token, fails the test. *)
let test_gated_gemma () =
  let token_set =
    match Sys.getenv_opt "HF_TOKEN" with
    | None | Some "" -> false  (* CI sets it to "" when the repository has no such secret. *)
    | Some _ -> true
  in
  Printf.printf "  Downloading Gemma 3 tokenizer...\n%!";
  match Dataprep.Bpe.from_pretrained "google/gemma-3-1b-pt" with
  | gemma -> check_large_tokenizer ~name:"gemma3" ~min_vocab_size:200000 gemma
  | exception Failure msg
    when (not token_set) && String.ends_with ~suffix:": HTTP Error: 401" msg ->
    incr tests_skipped;
    Printf.printf "  SKIP: Gemma 3 is gated and HF_TOKEN is not set: %s\n%!" msg

let test_integration () =
  Printf.printf "\n=== Integration Tests (from_pretrained) ===\n%!";

  (* Download + load GPT-2 *)
  Printf.printf "  Downloading GPT-2 tokenizer...\n%!";
  let gpt2 = Dataprep.Bpe.from_pretrained "openai-community/gpt2" in
  assert_int_eq ~name:"integration gpt2 vocab_size" ~expected:50257
    ~actual:(Dataprep.Bpe.vocab_size gpt2);
  assert_eq ~name:"integration gpt2 encode \"hello\""
    ~expected:[| 31373 |] ~actual:(Dataprep.Bpe.encode gpt2 "hello");

  (* Download + load SmolLM2 *)
  Printf.printf "  Downloading SmolLM2 tokenizer...\n%!";
  let smollm2 = Dataprep.Bpe.from_pretrained "HuggingFaceTB/SmolLM2-135M" in
  assert_int_eq ~name:"integration smollm2 vocab_size" ~expected:49152
    ~actual:(Dataprep.Bpe.vocab_size smollm2);

  (* Download + load Qwen 3 *)
  Printf.printf "  Downloading Qwen 3 tokenizer...\n%!";
  let qwen = Dataprep.Bpe.from_pretrained "Qwen/Qwen3-0.6B" in
  check_large_tokenizer ~name:"qwen3" ~min_vocab_size:100000 qwen;
  (* A round trip also succeeds without any merge. *)
  assert_eq ~name:"integration qwen3 encode \"Hello, world!\""
    ~expected:[| 9707; 11; 1879; 0 |] ~actual:(Dataprep.Bpe.encode qwen "Hello, world!");

  test_gated_gemma ();

  (* The fallback would hide that the library's own downloads fail. *)
  assert_int_eq ~name:"integration downloads that needed the system curl" ~expected:0
    ~actual:(Dataprep.Dataset_utils.For_tests.system_curl_runs ())

(* --------------------------------------------------------------------------
   Main
   -------------------------------------------------------------------------- *)

let () =
  (* 1. Always-run offline unit tests *)
  test_tiny_tokenizer ();
  test_merge_pairs ();
  test_nfc_normalization ();
  test_byte_level_utf8_roundtrip ();
  test_decode_unmapped_codepoints ();

  (* 2. Cached-file reference tests — run if files present, skip otherwise *)
  test_gpt2_cached ();
  test_smollm2_cached ();

  (* 3. Integration tests — only if explicitly requested *)
  let run_integration =
    try Sys.getenv "RUN_INTEGRATION_TESTS" = "1"
    with Not_found -> false
  in
  if run_integration then
    test_integration ()
  else
    Printf.printf "\n(Skipping integration tests — set RUN_INTEGRATION_TESTS=1 to run)\n%!";

  (* Summary *)
  Printf.printf "\n=== Summary ===\n";
  Printf.printf "Passed: %d\n" !tests_passed;
  Printf.printf "Failed: %d\n" !tests_failed;
  Printf.printf "Skipped: %d\n" !tests_skipped;
  if !tests_failed > 0 then begin
    Printf.printf "TESTS FAILED!\n";
    exit 1
  end else
    Printf.printf "ALL TESTS PASSED!\n"
