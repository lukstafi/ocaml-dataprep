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
   3. GPT-2 / SmolLM2 Reference Tests — require cached tokenizer files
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
  let home =
    try Sys.getenv "HOME"
    with Not_found -> try Sys.getenv "USERPROFILE" with Not_found -> "."
  in
  let cache_path = Filename.concat
    (Filename.concat
      (Filename.concat
        (Filename.concat home ".cache")
        "ocaml-dataprep")
      (Filename.concat "datasets" "tokenizers"))
    (Filename.concat sanitized "tokenizer.json")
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

  (* Gated models — Gemma 3, Qwen 3 *)
  (try
     Printf.printf "  Downloading Gemma 3 tokenizer...\n%!";
     let gemma = Dataprep.Bpe.from_pretrained "google/gemma-3-1b" in
     Printf.printf "  Gemma 3 vocab_size = %d\n%!" (Dataprep.Bpe.vocab_size gemma);
     assert_true ~name:"gemma3 vocab_size > 200000"
       (Dataprep.Bpe.vocab_size gemma > 200000);
     List.iter (fun s ->
       if String.length s > 0 then begin
         let ids = Dataprep.Bpe.encode gemma s in
         let decoded = Dataprep.Bpe.decode gemma ids in
         assert_str_eq ~name:(Printf.sprintf "gemma3 roundtrip %S" s)
           ~expected:s ~actual:decoded
       end
     ) ["Hello, world!"; "caf\xc3\xa9"; "The quick brown fox"; "a"]
   with Failure msg ->
     Printf.printf "  SKIP Gemma 3: %s\n%!" msg);

  (try
     Printf.printf "  Downloading Qwen 3 tokenizer...\n%!";
     let qwen = Dataprep.Bpe.from_pretrained "Qwen/Qwen3-0.5B" in
     Printf.printf "  Qwen 3 vocab_size = %d\n%!" (Dataprep.Bpe.vocab_size qwen);
     assert_true ~name:"qwen3 vocab_size > 100000"
       (Dataprep.Bpe.vocab_size qwen > 100000);
     List.iter (fun s ->
       if String.length s > 0 then begin
         let ids = Dataprep.Bpe.encode qwen s in
         let decoded = Dataprep.Bpe.decode qwen ids in
         assert_str_eq ~name:(Printf.sprintf "qwen3 roundtrip %S" s)
           ~expected:s ~actual:decoded
       end
     ) ["Hello, world!"; "caf\xc3\xa9"; "The quick brown fox"; "a"]
   with Failure msg ->
     Printf.printf "  SKIP Qwen 3: %s\n%!" msg)

(* --------------------------------------------------------------------------
   Main
   -------------------------------------------------------------------------- *)

let () =
  (* 1. Always-run offline unit tests *)
  test_tiny_tokenizer ();
  test_nfc_normalization ();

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
