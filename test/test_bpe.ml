(* test_bpe.ml — Tests for the BPE tokenizer module.
   Uses hard-coded reference tokenizations from Python transformers. *)

let tests_passed = ref 0
let tests_failed = ref 0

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
   GPT-2 Reference Tokenizations (from Python transformers)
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

(* --------------------------------------------------------------------------
   SmolLM2 Reference Tokenizations (from Python transformers)
   -------------------------------------------------------------------------- *)

let smollm2_references = [
  ("Hello, world!",  [| 19556; 28; 905; 17 |]);
  (" Hello",         [| 38699 |]);
  ("",               [| |]);
  ("  \n  ",         [| 256; 11181 |]);
  ("I'm can't",      [| 57; 5248; 416; 982 |]);
  ("a",              [| 81 |]);
]

(* --------------------------------------------------------------------------
   Test runner
   -------------------------------------------------------------------------- *)

let test_gpt2_reference tok =
  Printf.printf "\n=== GPT-2 Reference Tests ===\n%!";
  List.iter (fun (input, expected) ->
    let actual = Dataprep.Bpe.encode tok input in
    let name = Printf.sprintf "encode %S" input in
    assert_eq ~name ~expected ~actual
  ) gpt2_references

let test_gpt2_roundtrip tok =
  Printf.printf "\n=== GPT-2 Roundtrip Tests ===\n%!";
  List.iter (fun (input, _) ->
    if String.length input > 0 then begin
      let ids = Dataprep.Bpe.encode tok input in
      let decoded = Dataprep.Bpe.decode tok ids in
      let name = Printf.sprintf "roundtrip %S" input in
      assert_str_eq ~name ~expected:input ~actual:decoded
    end
  ) gpt2_references

let test_gpt2_vocab_size tok =
  Printf.printf "\n=== GPT-2 Vocab Size ===\n%!";
  assert_int_eq ~name:"vocab_size" ~expected:50257
    ~actual:(Dataprep.Bpe.vocab_size tok)

let test_gpt2_token_lookup tok =
  Printf.printf "\n=== GPT-2 Token Lookup ===\n%!";
  (* "!" has token id 0 in GPT-2 *)
  assert_true ~name:"token_to_id '!'" (Dataprep.Bpe.token_to_id tok "!" = Some 0);
  assert_true ~name:"id_to_token 0" (Dataprep.Bpe.id_to_token tok 0 = Some "!");
  assert_true ~name:"token_to_id nonexistent" (Dataprep.Bpe.token_to_id tok "NONEXISTENT_TOKEN_XYZ" = None);
  assert_true ~name:"id_to_token -1" (Dataprep.Bpe.id_to_token tok (-1) = None)

let test_smollm2_reference tok =
  Printf.printf "\n=== SmolLM2 Reference Tests ===\n%!";
  List.iter (fun (input, expected) ->
    let actual = Dataprep.Bpe.encode tok input in
    let name = Printf.sprintf "encode %S" input in
    assert_eq ~name ~expected ~actual
  ) smollm2_references

let test_smollm2_roundtrip tok =
  Printf.printf "\n=== SmolLM2 Roundtrip Tests ===\n%!";
  List.iter (fun (input, _) ->
    if String.length input > 0 then begin
      let ids = Dataprep.Bpe.encode tok input in
      let decoded = Dataprep.Bpe.decode tok ids in
      let name = Printf.sprintf "roundtrip %S" input in
      assert_str_eq ~name ~expected:input ~actual:decoded
    end
  ) smollm2_references

let test_smollm2_vocab_size tok =
  Printf.printf "\n=== SmolLM2 Vocab Size ===\n%!";
  assert_int_eq ~name:"vocab_size" ~expected:49152
    ~actual:(Dataprep.Bpe.vocab_size tok)

let () =
  (* Load GPT-2 tokenizer *)
  Printf.printf "Loading GPT-2 tokenizer...\n%!";
  let gpt2 = Dataprep.Bpe.from_pretrained "openai-community/gpt2" in

  test_gpt2_vocab_size gpt2;
  test_gpt2_reference gpt2;
  test_gpt2_roundtrip gpt2;
  test_gpt2_token_lookup gpt2;

  (* Load SmolLM2 tokenizer *)
  Printf.printf "\nLoading SmolLM2 tokenizer...\n%!";
  let smollm2 = Dataprep.Bpe.from_pretrained "HuggingFaceTB/SmolLM2-135M" in

  test_smollm2_vocab_size smollm2;
  test_smollm2_reference smollm2;
  test_smollm2_roundtrip smollm2;

  (* Integration tests for gated models — require HF_TOKEN and RUN_INTEGRATION_TESTS=1 *)
  let run_integration =
    try Sys.getenv "RUN_INTEGRATION_TESTS" = "1"
    with Not_found -> false
  in
  if run_integration then begin
    Printf.printf "\n=== Integration Tests (gated models) ===\n%!";

    (* Gemma 3 *)
    (try
       Printf.printf "Loading Gemma 3 tokenizer...\n%!";
       let gemma = Dataprep.Bpe.from_pretrained "google/gemma-3-1b" in
       Printf.printf "Gemma 3 vocab_size = %d\n%!" (Dataprep.Bpe.vocab_size gemma);
       assert_true ~name:"gemma3 vocab_size > 200000"
         (Dataprep.Bpe.vocab_size gemma > 200000);
       (* Roundtrip tests *)
       List.iter (fun s ->
         if String.length s > 0 then begin
           let ids = Dataprep.Bpe.encode gemma s in
           let decoded = Dataprep.Bpe.decode gemma ids in
           let name = Printf.sprintf "gemma3 roundtrip %S" s in
           assert_str_eq ~name ~expected:s ~actual:decoded
         end
       ) ["Hello, world!"; "caf\xc3\xa9"; "The quick brown fox"; "a"]
     with Failure msg ->
       Printf.printf "  SKIP Gemma 3: %s\n%!" msg);

    (* Qwen 3 *)
    (try
       Printf.printf "Loading Qwen 3 tokenizer...\n%!";
       let qwen = Dataprep.Bpe.from_pretrained "Qwen/Qwen3-0.5B" in
       Printf.printf "Qwen 3 vocab_size = %d\n%!" (Dataprep.Bpe.vocab_size qwen);
       assert_true ~name:"qwen3 vocab_size > 100000"
         (Dataprep.Bpe.vocab_size qwen > 100000);
       (* Roundtrip tests *)
       List.iter (fun s ->
         if String.length s > 0 then begin
           let ids = Dataprep.Bpe.encode qwen s in
           let decoded = Dataprep.Bpe.decode qwen ids in
           let name = Printf.sprintf "qwen3 roundtrip %S" s in
           assert_str_eq ~name ~expected:s ~actual:decoded
         end
       ) ["Hello, world!"; "caf\xc3\xa9"; "The quick brown fox"; "a"]
     with Failure msg ->
       Printf.printf "  SKIP Qwen 3: %s\n%!" msg)
  end else
    Printf.printf "\n(Skipping integration tests — set RUN_INTEGRATION_TESTS=1 to run)\n%!";

  (* Summary *)
  Printf.printf "\n=== Summary ===\n";
  Printf.printf "Passed: %d\n" !tests_passed;
  Printf.printf "Failed: %d\n" !tests_failed;
  if !tests_failed > 0 then begin
    Printf.printf "TESTS FAILED!\n";
    exit 1
  end else
    Printf.printf "ALL TESTS PASSED!\n"
