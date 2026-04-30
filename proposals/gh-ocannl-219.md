# Proposal: Integrate with `polars-ocaml` (research plan)

Source task: [ahrefs/ocannl#219](https://github.com/ahrefs/ocannl/issues/219).
Milestone: OCANNL v1.0. Effort: medium.

## Goal

Decide whether and how to integrate the [polars-ocaml](https://github.com/mt-caret/polars-ocaml) bindings as a tabular-data on-ramp for OCANNL training. The primary deliverable of this round is a *go / no-go / fork* decision backed by a small spike, not a finished integration. If the spike succeeds, a follow-up proposal will specify the implementation.

## Acceptance Criteria

This is deliberately a research-plan proposal because the upstream landscape has hard blockers (see Context). The research round is "done" when one of the following branches is reached, with a written recommendation in the task notes:

- **Branch A — go**: A throwaway spike (in a scratch worktree, not merged) loads `data/iris.csv` via polars-ocaml on the user's macOS arm64 box, extracts the four numeric columns, copies them into `Bigarray.Array1` of `Float32`, and prints the first five rows. Falsifier: spike command fails to build, fails to run, or produces values that do not match the CSV bit-for-bit (within `1e-6` tolerance for floats). If A succeeds, a follow-up implementation proposal lands at `proposals/gh-ocannl-219-impl.md` with the API surface frozen.
- **Branch B — no-go**: Document the blocker (most likely: OCaml-version incompatibility, see below) in the task notes and on issue #219, and either close #219 as "Not planned for v1.0" or reduce its scope to a `Csv` → `Bigarray` loader that does not depend on polars-ocaml.
- **Branch C — fork / upstream**: If the only blocker is missing API (e.g., no `Series.to_bigarray`), open an issue or PR against `mt-caret/polars-ocaml` proposing a zero-copy bridge, and pause #219 until upstream responds. Falsifier: the upstream issue/PR exists and is linked from #219.

The research round must produce, in the task notes:
1. Confirmed status of polars-ocaml maintenance and OCaml-version compatibility (current findings: see Context — please verify before committing to Branch A).
2. A short paragraph on null/missing-value semantics: how does the spike handle a column with nulls? (drop, sentinel, mask tensor — pick one and justify).
3. The chosen branch (A/B/C) and a one-paragraph rationale.

## Context

### Cross-repo placement (ambiguity #1, must be resolved before any code lands)

A polars bridge can plausibly live in either:
- **`ocaml-dataprep`** — already houses dataset loaders (MNIST/CIFAR-10, BPE tokenizers) and treats `Bigarray` as its output contract. A `Dataprep.Polars` sub-module would slot in alongside `Dataprep.Mnist`. **Recommended placement.** Reasons: (a) keeps OCANNL's dep graph free of `core_unix` / `ppx_jane`, (b) matches the existing pattern where dataprep produces Bigarrays and OCANNL consumes them, (c) lets the v1.0 OCANNL release ship without taking a hard dependency on a stale upstream.
- **`ahrefs/ocannl`** — closer to the issue, but pulls a heavy Jane Street + Rust dependency tree directly into the neural-net library.

This proposal is filed in `ocaml-dataprep` on the strength of that recommendation. If the user prefers OCANNL placement, the proposal needs to move and the OCANNL pause (see "Audit pause" below) applies.

### Upstream audit findings (2026-04-30)

These were surfaced while drafting this proposal and are the reason it is a research plan, not an implementation spec:

- **OCaml-version incompatibility (likely blocker).** `polars-ocaml`'s `polars.opam` constrains `ocaml { < "5.0.0" }`. `ocaml-dataprep` requires `ocaml >= 5.1.0` and OCANNL requires `ocaml >= 5.3.0`. Without an upstream change relaxing this constraint, the integration cannot build in either target repo. Verify by attempting `opam install polars` on the user's switch before doing any spike.
- **Stale upstream.** Last commit on `mt-caret/polars-ocaml` main is 2024-08-22 (~20 months stale at the time of writing). Repo self-describes as "very much WIP. Please expect breakages and large changes in API."
- **No zero-copy extraction.** `lib/series.mli` exposes `to_list` and `to_option_list` but no `to_bigarray` / `to_array`. The "Arrow buffers map cleanly to Bigarray" intuition from the tentative design is true in principle (Polars uses Arrow internally), but the OCaml binding does not expose that buffer today. Any v1 bridge therefore goes `Series -> 'a list -> Bigarray`, which is O(n) extra copy and O(n) extra allocation. Acceptable for medium datasets; not acceptable for streaming.
- **Heavy dependency footprint.** polars-ocaml depends on `core`, `core_unix`, `ppx_jane`, `ppx_typed_fields`, and a Rust `cargo` build (`conf-rust-2021`). dataprep currently has none of these; OCANNL has none of these. Adding the dep is a meaningful change to the install story for both.

### OCANNL-side seam (no changes expected from this proposal)

The OCANNL constructors that a polars bridge would target already exist and are stable:
- `Tensor.Operation.reshape ~l ?b ?i ?o ndarray` — copies if padding is inferred, otherwise shares host memory with the `Ir.Ndarray.t`.
- `Tensor.Operation.wrap ~l ?b ?i ?o ndarray` — assumes no padding, takes dimensions from the ndarray.
- `Tensor.Operation.rebatch ~l ndarray` — takes the leading axis as batch.

So the bridge contract on the OCANNL side is "produce an `Ir.Ndarray.t`," and on the dataprep side it is "produce a `Bigarray.Genarray.t` of the right precision." No new OCANNL API is needed. Code pointers: `~/ocannl-staging/tensor/operation.ml:655-687`.

### Audit pause

Per harness memory (2026-02-09 onward), OCANNL autonomous work is paused for the user's hands-on quality audit. This proposal targets `ocaml-dataprep`, which is *not* under the same pause, so a Branch-A spike could in principle proceed there — but please confirm the pause scope before launching a coder. If the recommendation flips to the OCANNL repo, the pause applies and this task should defer to the user.

### Open design ambiguities (would feed an implementation proposal, not this one)

These are surfaced now so that a follow-up implementation proposal can pin them down. They are deliberately not answered here:

1. **Cross-repo placement** — see above; recommended `ocaml-dataprep`, but user should confirm.
2. **Null / missing handling.** Three reasonable answers: drop rows containing nulls (simplest, lossy); fill with a user-supplied sentinel (NaN for floats, 0 for ints); produce a parallel mask tensor (`Bigarray` of `Int8_unsigned` 0/1 alongside the value array). OCANNL has no native mask-tensor abstraction today; introducing one is out of scope.
3. **Categorical encoding.** Polars supports a `Categorical` dtype. Decide whether one-hot expansion happens on the polars side (`DataFrame.to_dummies`, if exposed) or the OCANNL side (a `one_hot` op on integer tensors). Tentatively: polars side, since the categorical metadata lives there.
4. **Lazy vs eager.** Polars's lazy frames defer computation until `collect`. The bridge could (a) require the user to `collect` first and accept a `DataFrame`, or (b) accept a `LazyFrame` and call `collect` internally. Recommend (a) for v1 — keeps the boundary clean.
5. **Polars-OCaml dependency footprint for v1.0.** Even if Branch A succeeds, taking on a Rust-built, Jane-Street-stacked, semi-maintained dependency is a meaningful cost for OCANNL's v1.0. Worth a separate user decision.
6. **Cross-platform.** User runs macOS arm64 (mac-studio + macbook-pro). `polars-ocaml`'s CI badges should be checked for arm64 wheels; the spike on the user's box is the real test.

### Minor: existing dataprep conventions

For reference if Branch A proceeds and the implementation lands here:
- Public API exposed via `lib/dataprep.ml` re-exports (see `Dataprep.Mnist`, `Dataprep.Cifar10`, `Dataprep.Bpe`). A new module would follow `lib/polars.ml` + `lib/polars.mli` + a re-export.
- Tests live in `test/`; an integration test against `data/iris.csv` (which would need to be added) is the falsifier for Branch A's "values match bit-for-bit" criterion.
- Proposals live under `proposals/` (not `docs/proposals/`); existing example: `proposals/task-a77b1895-proposal.md`.

## Approach

The work fits into one short spike round, regardless of which branch wins:

1. **Compatibility probe (≤30 min).** On the user's macOS arm64 switch, run `opam install polars` (or `opam pin polars https://github.com/mt-caret/polars-ocaml.git`) and capture the failure or success. If the OCaml-5 incompatibility is real, jump to Branch B. No code changes.
2. **(If step 1 succeeds) Spike (≤2 h).** In a throwaway worktree of `ocaml-dataprep`, write ~50 lines: load `data/iris.csv` via `Polars.DataFrame.read_csv`, extract one column with `Series.to_list Float`, copy into a `Bigarray.Array1.t Float32 C_layout`, and print. Compare against a hand-computed ground truth from the CSV. This is Branch A's falsifier.
3. **(If step 1 fails) Upstream probe (≤30 min).** Search `mt-caret/polars-ocaml` issues for OCaml-5 work. If none exists, open one summarizing the blocker. Either way, decide between Branch B (close #219) and Branch C (wait on upstream) based on how active any response thread is.
4. **Write the decision.** Update task notes with the chosen branch, the spike output (or the blocker description), and the open-ambiguities answers that became forced (e.g., null handling if Branch A surfaced any).

If Branch A succeeds, the *next* proposal — not this one — specifies the API:
```
val tensor_of_series :
  ?precision:Ir.Ndarray.prec -> ?null:[`Drop | `Fill of float] ->
  Polars.Series.t -> (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
val ndarray_of_dataframe :
  Polars.DataFrame.t -> string list -> Ir.Ndarray.t
```
plus an `examples/iris_train.ml` driver. Not in scope here.

## Notes for the orchestrator

Recommended `start_confidence: low` — the upstream-version blocker means the very first command (`opam install polars`) is likely to fail, and the user will need to weigh whether to invest in upstream fixes vs. drop the integration for v1.0. Defer to the user before launching a slot.
