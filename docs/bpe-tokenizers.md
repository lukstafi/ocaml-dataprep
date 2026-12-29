# BPE Tokenizers for GPT-2, Gemma 3, Qwen 3, SmolLM2

## Motivation

ocaml-dataprep currently only offers a character-level bigram tokenizer for a 28-character alphabet (`lib/names.ml`). To support inference with real language models (GPT-2 for benchmarking; Gemma 3, Qwen 3, SmolLM2 for sub-1B parameter models), the library needs subword tokenizers that produce token IDs identical to the reference implementations.

GitHub issue: https://github.com/lukstafi/ocaml-dataprep/issues/2

## Current State

- **`lib/names.ml`**: Character-level bigram tokenizer (28 tokens: `.`, space, a-z). Not usable as a base for BPE.
- **`lib/dataset_utils.ml`**: File download/caching infrastructure (`ensure_file`, `download_file`, `get_cache_dir`) already supports downloading and caching remote files. This can be reused for vocabulary file downloads.
- **Dependencies**: The project uses `base`, `stdio`, `camlzip`, `csv`, `curl`, `dune-site`. Notably absent: a JSON parser and a Unicode-aware regex library, both of which are needed.
- **Build**: Dune 3.18, OCaml >= 5.1.0. Single library target `dataprep`.

Key files:
- `lib/dune` -- library definition
- `lib/dataset_utils.ml` / `.mli` -- download and caching utilities
- `lib/names.ml` -- existing (unrelated) tokenizer
- `dune-project` -- package metadata and dependencies

## Proposed Change

Add a BPE tokenizer module to the library that can load and run tokenizers for GPT-2, Gemma 3, Qwen 3, and SmolLM2.

### Unified approach via HuggingFace `tokenizer.json`

All four model families publish a `tokenizer.json` file on HuggingFace Hub in a common JSON format that contains:
- The vocabulary (token string to token ID mapping)
- The merge list (ordered byte-pair merges)
- Pre-tokenization rules (regex patterns, normalization)
- Special tokens (BOS, EOS, PAD, etc.)

Parsing this single format covers all four tokenizers, avoiding the need for separate SentencePiece protobuf parsing or tiktoken base64 decoding.

Vocabulary sources:
- GPT-2: `openai-community/gpt2`
- Gemma 3: `google/gemma-3-1b-pt`
- Qwen 3: `Qwen/Qwen3-0.6B`
- SmolLM2: `HuggingFaceTB/SmolLM2-135M`

### Public interface

```ocaml
type t
(** An opaque tokenizer value. *)

val load : string -> t
(** [load path] loads a tokenizer from a HuggingFace [tokenizer.json] file on disk. *)

val from_pretrained : string -> t
(** [from_pretrained model_name] downloads (if not cached) and loads the tokenizer
    for the given HuggingFace model name, e.g. ["openai-community/gpt2"]. *)

val encode : t -> string -> int array
(** Tokenize a UTF-8 string into token IDs. *)

val decode : t -> int array -> string
(** Decode token IDs back into a UTF-8 string. *)

val vocab_size : t -> int
(** Return the vocabulary size. *)
```

### New dependencies

- **`yojson`** -- JSON parsing for `tokenizer.json`
- **`pcre2`** -- Unicode-aware regex for pre-tokenization patterns (GPT-2's pattern uses `\p{L}`, `\p{N}` Unicode categories and lookahead, which rules out OCaml's `Str` and `re`; `pcre2` builds cleanly on Windows/mingw-w64, unlike the legacy `pcre` bindings which have an LLP64 pointer bug)

### Acceptance criteria

1. `encode` / `decode` roundtrip: `decode(encode(s)) = s` for valid UTF-8 input.
2. GPT-2 compatibility: identical token IDs to Python `tiktoken` or `transformers` for a test corpus.
3. Gemma 3, Qwen 3, SmolLM2 compatibility: identical token IDs to the respective HuggingFace `transformers` tokenizer for a test corpus.
4. Vocabulary files are downloaded and cached via `dataset_utils.ml` infrastructure.
5. `.mli` interface file provided.
6. At least GPT-2 has correctness tests against reference tokenizations (edge cases: empty string, whitespace-only, Unicode, special tokens, long text).

### Edge cases to consider

- **Byte fallback tokens**: Some tokenizers (Gemma, SmolLM2) use byte fallback for unknown bytes (`<0x00>` through `<0xFF>`). The decoder must handle these.
- **Pre-tokenization differences**: Each model family uses a different pre-tokenization regex. The `tokenizer.json` specifies these, but the OCaml regex engine must support the required Unicode properties.
- **Special tokens**: BOS/EOS handling varies per model. The encoder should optionally prepend/append special tokens.
- **Normalization**: Some tokenizers apply NFC/NFKC normalization or whitespace normalization before tokenization.
- **Large vocabularies**: Gemma 3 has 256k tokens. Data structures must handle this efficiently (hash tables, not association lists).

## Scope

**In scope:**
- Core BPE encode/decode engine
- HuggingFace `tokenizer.json` parser
- `from_pretrained` downloader using existing `dataset_utils.ml`
- Correctness tests against reference tokenizations
- `.mli` interface

**Out of scope:**
- Training new BPE vocabularies (only loading pre-trained ones)
- SentencePiece `.model` protobuf parsing (using `tokenizer.json` instead)
- Streaming/incremental tokenization
- Token-level probabilities or alignment information
- Modifications to existing modules (`names.ml`, dataset loaders)

**Dependencies:**
- `gh-ocaml-dataprep-1` (validate dataset downloaders) is completed, so `dataset_utils.ml` is stable.
- No other blocking dependencies.
