(** Byte-pair encoding tokenizers loaded from the Hugging Face [tokenizer.json] format.

    Compatible with the GPT-2, Gemma 3, Qwen 3 and SmolLM2 tokenizers. *)

type t
(** A tokenizer. *)

val load : string -> t
(** [load path] is the tokenizer described by the [tokenizer.json] file at [path].

    @raise Failure if the JSON is malformed or uses an unsupported model or pre-tokenizer type. *)

val from_pretrained : ?auth_token:string -> string -> t
(** [from_pretrained ?auth_token model_id] is the tokenizer of the Hugging Face model [model_id],
    for instance ["openai-community/gpt2"], ["HuggingFaceTB/SmolLM2-135M"] or ["Qwen/Qwen3-0.6B"].

    Its [tokenizer.json] is downloaded on first use into
    [Dataset_utils.get_cache_dir "tokenizers"]; later calls read the cached copy.

    @param auth_token
      a Hugging Face access token, needed for gated models such as Gemma 3. Defaults to the
      [HF_TOKEN] environment variable. With [""], from either, the request is sent without a
      token; an empty argument does not fall back to the variable.
    @raise Failure if the download fails or the tokenizer format is unsupported. *)

val encode : t -> string -> int array
(** [encode t s] is the token IDs of the UTF-8 string [s]; [[||]] if [s] is empty. *)

val decode : t -> int array -> string
(** [decode t ids] is the UTF-8 string that the token IDs [ids] stand for; [""] if [ids] is empty.

    @raise Failure if an ID is not in the vocabulary. *)

val vocab_size : t -> int
(** [vocab_size t] is the number of tokens in the vocabulary of [t], added (special) tokens
    included. *)

val token_to_id : t -> string -> int option
(** [token_to_id t token] is the ID of [token], or [None] if it is not in the vocabulary. *)

val id_to_token : t -> int -> string option
(** [id_to_token t id] is the token with the ID [id], or [None] if there is none. *)

module For_tests : sig
  val from_pretrained : server:string -> cache_dir:string -> ?auth_token:string -> string -> t
  (** {!Bpe.from_pretrained} with another server, given as the start of a URL, and another cache
      directory. *)
end
