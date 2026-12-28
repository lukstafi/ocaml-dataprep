(** The half moons synthetic dataset: two interleaving half circles, a toy binary classification
    task. *)

(** Generation parameters. *)
module Config : sig
  type t = {
    noise_range : float;
        (** Maximum absolute noise added to each coordinate before rounding. Use a nonnegative
            value with a finite doubled range. With [0.] every point lies on its moon. *)
    seed : int option;
        (** If given, the random generator is reseeded first, making the result reproducible.
            Otherwise generation continues from the current state of the generator, which
            {!Circles} shares. *)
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
