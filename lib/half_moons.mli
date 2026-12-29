(** The half moons synthetic dataset: two interleaving half circles, a toy binary classification
    task. *)

(** Generation parameters. *)
module Config : sig
  type t = {
    noise_range : float;
        (** Maximum absolute noise added to each coordinate before rounding.
            With [0.] every point lies on its moon to the chosen precision. *)
    seed : int option;
        (** If given, the call draws from a generator of its own started from this seed, so the
            result is reproducible, also when other calls run at the same time.

            Otherwise the call draws from a generator shared with {!Circles}, which continues
            from where the last call to finish, seeded or not, left it. The result then depends
            on the calls before it and, when other calls run at the same time, on timing:
            unseeded calls divide the shared draws among themselves, and a seeded call moves the
            shared generator when it finishes. *)
  }

  val default : t
  (** [{ noise_range = 0.1; seed = None }]. *)
end

val generate :
  ?config:Config.t ->
  len:int ->
  unit ->
  (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Genarray.t
  * (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Genarray.t
(** [generate ?config ~len ()] is [(coordinates, labels)] for [2 * len] points, [len] on each moon.

    [coordinates] has shape [[|2 * len; 2|]] and [labels] has shape [[|2 * len; 1|]]. The moons
    alternate: even rows are on the first moon, labelled [1.0], and odd rows are on the second,
    labelled [-1.0].

    @param config defaults to {!Config.default}.
    @param len the number of points on each moon. *)

val generate_single_prec :
  ?config:Config.t ->
  len:int ->
  unit ->
  (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Genarray.t
  * (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Genarray.t
(** Like {!generate}, with single precision elements. *)
