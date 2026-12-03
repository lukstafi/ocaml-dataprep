(** A list of first names with a character-level vocabulary, for bigram and other small language
    models. *)

val read_names : unit -> string list
(** [read_names ()] is the bundled list of about 32,000 lowercase names, in file order.

    @raise Failure if the installed [names.txt] cannot be found. *)

(** {1 Vocabulary} *)

val letters_with_dot : char list
(** The vocabulary: ['.'], then [' '], then ['a'] to ['z']. ['.'] marks the start and the end of a
    name, and [' '] is available as a padding token. A character's position in this list is its
    index. *)

val dict_size : int
(** The length of {!letters_with_dot}, 28. *)

val char_index : char -> int
(** [char_index c] is the position of [c] in {!letters_with_dot}.

    @raise Failure if [c] is not in the vocabulary. *)

val char_to_one_hot : char -> float array
(** [char_to_one_hot c] is an array of length {!dict_size} holding [1.] at [char_index c] and [0.]
    elsewhere.

    @raise Failure if [c] is not in the vocabulary. *)

(** {1 Bigrams} *)

val get_all_bigrams : unit -> (char * char) list
(** [get_all_bigrams ()] is every pair of adjacent characters in every name of {!read_names}, each
    name being delimited by ['.'] on both sides: ["ava"] contributes [('.', 'a')], [('a', 'v')],
    [('v', 'a')] and [('a', '.')].

    @raise Failure if the installed [names.txt] cannot be found. *)

val bigrams_to_indices : (char * char) list -> (int * int) list
(** [bigrams_to_indices bigrams] maps both characters of each pair through {!char_index}.

    @raise Failure if a character is not in the vocabulary. *)
