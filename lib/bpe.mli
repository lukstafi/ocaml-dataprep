(** BPE tokenizer compatible with HuggingFace tokenizer.json format.

    Supports GPT-2, Gemma 3, Qwen 3, and SmolLM2 tokenizers via the unified
    HuggingFace [tokenizer.json] format. *)

type t
(** An opaque tokenizer value. *)

val load : string -> t
(** [load path] loads a tokenizer from a local HuggingFace [tokenizer.json] file.

    {2 Parameters}
    - path: path to a [tokenizer.json] file on disk.

    {2 Returns}
    - a tokenizer instance.

    {2 Raises}
    - [Failure] if the JSON is malformed or uses an unsupported model/pre-tokenizer type. *)

val from_pretrained : ?auth_token:string -> string -> t
(** [from_pretrained ?auth_token model_id] downloads (if not cached) and loads the
    tokenizer for the given HuggingFace model ID.

    Examples of model IDs:
    - ["openai-community/gpt2"]
    - ["HuggingFaceTB/SmolLM2-135M"]
    - ["google/gemma-3-1b"] (requires auth token)

    Gated models require [auth_token] or the [HF_TOKEN] environment variable.

    {2 Parameters}
    - auth_token: optional HuggingFace API token for gated models.
    - model_id: HuggingFace model identifier.

    {2 Returns}
    - a tokenizer instance.

    {2 Raises}
    - [Failure] on download error or unsupported tokenizer format. *)

val encode : t -> string -> int array
(** [encode t s] tokenizes a UTF-8 string into an array of token IDs.

    Returns [\[||\]] for an empty input string.

    {2 Parameters}
    - t: the tokenizer.
    - s: the input UTF-8 string.

    {2 Returns}
    - an array of token IDs. *)

val decode : t -> int array -> string
(** [decode t ids] decodes an array of token IDs back into a UTF-8 string.

    Returns [""] for an empty input array.

    {2 Parameters}
    - t: the tokenizer.
    - ids: an array of token IDs.

    {2 Returns}
    - the decoded UTF-8 string.

    {2 Raises}
    - [Failure] if any token ID is not in the vocabulary or added tokens. *)

val vocab_size : t -> int
(** [vocab_size t] returns the total number of tokens in the vocabulary,
    including any added (special) tokens.

    {2 Parameters}
    - t: the tokenizer.

    {2 Returns}
    - the vocabulary size. *)

val token_to_id : t -> string -> int option
(** [token_to_id t token] looks up a token string's ID.

    {2 Parameters}
    - t: the tokenizer.
    - token: the token string.

    {2 Returns}
    - [Some id] if the token is in the vocabulary, [None] otherwise. *)

val id_to_token : t -> int -> string option
(** [id_to_token t id] looks up a token ID's string representation.

    {2 Parameters}
    - t: the tokenizer.
    - id: the token ID.

    {2 Returns}
    - [Some token] if the ID is in the vocabulary, [None] otherwise. *)
