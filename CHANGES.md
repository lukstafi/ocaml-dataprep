## 0.1.2 (2026-12-30)

- On Windows, extraction works with GNU tar, such as the one of Git for Windows or MSYS. With it,
  0.1.1 fails to unpack into the default cache: GNU tar misread an absolute path, and a directory
  whose name starts with a letter such as `t` or `n`. The message suggested that the archive was
  damaged.
- What a killed download, extraction or decompression leaves in the cache, `dataprep-*.part`, is
  removed by the next one that writes to the same directory. The files of a living process are not
  touched: it holds a lock. Machines that share a cache over a network file system that does not
  share locks must have distinct host names. What version 0.1.1 or older left has no lock and stays;
  delete it by hand when no process is writing.
- `Bpe.from_pretrained` sends no `Authorization` header when the token is the empty string. The token
  is `~auth_token` if given, otherwise `HF_TOKEN`. It sent the header without a token before.

## 0.1.1 (2026-12-29)

- Reject CIFAR-10 batches with the wrong record count. MNIST and Fashion-MNIST publish
  decompressed files only after success and report truncated IDX files by name.
- `Cifar10.load` extracts beside its cache directory and renames the result only when all six
  batches are complete, so an interrupted extraction no longer stops later calls. An incomplete
  `cifar-10-batches-bin` directory left by version 0.1.0 is refused; the message says to delete it.
- Add `Dataset_utils.ensure_extracted_dir`, which does this for an archive that holds one directory.
- Each download writes to a temporary file of its own, so two processes that download the same file
  no longer damage it. The one that finishes second keeps the file of the first.
- `download_file` and `download_file_with_headers` keep an existing file instead of replacing it.
  Delete it first to download it again.
- The system `curl` fallback ignores the user's `.curlrc`. Proxy environment variables still work.
- The system `curl` fallback no longer has the request headers, such as the Hugging Face token, on
  its command line, where other users of the machine could read them.
- The system `curl` fallback runs only when libcurl itself fails, such as on a TLS or connection
  error. An HTTP error, 5xx included, ends the download with that error, and the request headers are
  not sent a second time.
- On Windows, the library's own HTTPS downloads use the certificate store of the system. They failed
  before and needed the system `curl`, unless `CURL_CA_BUNDLE` or `SSL_CERT_FILE` named a bundle.
- Downloads stop when they stall (less than 1000 bytes per second for 60 seconds) instead of after
  5 minutes in total, so a large file from a slow server now arrives.
- Downloads refuse dangling symlinks and destinations that resolve to non-regular files.
- Gzip decompression refuses dangling symlinks and destinations that resolve to non-regular files.
- On Windows, gzip decompression no longer fails when another process publishes the same file at the
  same moment and has it open.
- `Dataset_utils.ensure_decompressed_gz` raises `Failure` instead of `Sys_error` or
  `Unix.Unix_error` when it cannot read the gzip file, or cannot look up, write or rename the
  decompressed one. It no longer reports that it decompressed a file when it kept the one of another
  process.
- `Bpe.load` reads `tokenizer.json` files whose merges are pairs instead of strings, such as the one
  of Qwen 3. It refused them before.
- The user agent of downloads is `ocaml-dataprep`, without a version.
- Add `Mnist.For_tests` and `Cifar10.For_tests` entry points for parsing local fixtures.
- Bound the noise added to each `Half_moons` coordinate by `noise_range`. With positive noise,
  `Half_moons` generates different data for the same seed.
- Fix a rare negative random draw in `Circles`. Its data for the same seed is otherwise unchanged.
- Fix constant random draws in `Half_moons` and `Circles` for seed `-1` and its 32-bit aliases.
  Their data for these seeds changes.
- `Half_moons` and `Circles` calls with a seed give the same data also when other calls run at the
  same time, in other domains or threads.

Known gap: the Gemma 3 tokenizer has never been tested, because its files need a Hugging Face
token that this repository's CI does not have
([#32](https://github.com/lukstafi/ocaml-dataprep/issues/32)).

## 0.1.0 (2026-12-04)

Initial release.

### Dataset loaders

- `Mnist`: MNIST and Fashion-MNIST, downloaded on first use and cached under
  `~/.cache/ocaml-dataprep/`.
- `Cifar10`: CIFAR-10, read from the binary distribution.
- `Dataset_utils`: shared download/cache helpers. Downloads go to a `.part` file renamed
  atomically on success; the `CURL_CA_BUNDLE` / `SSL_CERT_FILE` environment overrides are honored
  when the linked libcurl ships without a CA bundle; when libcurl still fails, the system `curl`
  command is used as a fallback (with `--ssl-revoke-best-effort` on Windows).

### Synthetic data

- `Half_moons` and `Circles` generators for toy classification tasks.
- `Names`: character-level bigram tokenization over a bundled names list (installed via
  dune-site).

### Tokenizers

- `Bpe`: byte-level BPE tokenizers loaded from Hugging Face `tokenizer.json`, compatible with
  GPT-2, SmolLM2, Gemma 3 and Qwen 3 (`load`, `from_pretrained`, `encode`, `decode`, `vocab_size`,
  `token_to_id`, `id_to_token`). Gated models take `HF_TOKEN` or `~auth_token`. Supports NFC/NFKC
  normalization, `Split` pre-tokenization and the `Strip` decoder; UTF-8 handling uses `uutf`.

### Platform support

- Builds on Linux, macOS and Windows (mingw-w64); regex support moved from `pcre` to `pcre2` for
  the Windows build.
