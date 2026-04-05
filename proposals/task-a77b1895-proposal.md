# Proposal: Replace hand-rolled UTF-8 helpers with uutf

## Goal

Replace three hand-rolled UTF-8 functions in `lib/bpe.ml` (`encode_bytes_to_unicode`, `decode_unicode_to_bytes`, `utf8_chars`) with calls to the `uutf` library, eliminating ~85 lines of manual bit-shifting code.

## Acceptance Criteria

- `encode_bytes_to_unicode` replaced with `Uutf.Buffer.add_utf_8` or equivalent
- `decode_unicode_to_bytes` replaced with `Uutf.String.fold_utf_8` decoding
- `utf8_chars` replaced with `Uutf.String.fold_utf_8` character splitting
- `uutf` added as opam dependency in dune-project and bpe library
- All existing BPE tokenizer tests pass unchanged
- No behavioral change for valid UTF-8 input

## Context

- `uutf` is already a transitive dependency via `uunf` (used for normalization)
- The hand-rolled functions manually encode/decode UTF-8 byte sequences using bit-shifting and masking
- The `uutf` package (Daniel Buenzli) is the standard OCaml library for UTF-8 encoding/decoding
