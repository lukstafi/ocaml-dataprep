(** Pseudo-random number generators of low statistical quality whose sequences are the same on every
    platform and OCaml version.

    This module is internal, not re-exported by {!Dataprep}. {!Half_moons} and {!Circles} draw from
    {!Random_for_tests}, and what they generate for a given seed is pinned by their users' test
    expectations, so the sequences below must not change. *)

(** A generator with a single global state. *)
module type Random = sig
  val init : int -> unit
  (** [init seed] resets the state, so that the following draws depend only on [seed]. *)

  val float_range : float -> float -> float
  (** [float_range low high] draws a float from an interval set by [low] and [high]; the
      implementations differ in which. *)

  val char : unit -> char
  (** [char ()] returns a character with code in [0] through [255]. *)

  val int : int -> int
  (** [int high] draws an integer between [0] inclusive and [high] exclusive. [high] must be
      positive and representable as a signed 32-bit integer. *)
end

module Random_for_tests : Random
(** A 32-bit xorshift generator. For ordered finite endpoints with a finite width,
    [float_range low high] lies between [low] and [high], inclusive of either bound due to
    floating-point rounding. *)

module Random_for_dummy_tests : Random
(** A counter in place of a generator: successive draws are consecutive values, wrapping at 10000.
    [float_range low high] lies between [low] and [high]. *)
