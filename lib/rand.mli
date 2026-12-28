(** Pseudo-random number generators of low statistical quality whose sequences are the same on every
    platform and OCaml version.

    This module is internal, not re-exported by {!Dataprep}. {!Half_moons} and {!Circles} draw from
    {!Random_for_tests}, and what they generate for a given seed is pinned by their users' test
    expectations, so the sequences below must not change. Before the first opam release, the
    sequence for seed [-1] and its 32-bit aliases was corrected to escape the zero state. *)

(** A generator with a single global state. *)
module type Random = sig
  val init : int -> unit
  (** [init seed] resets the state, so that the following draws depend only on [seed]. *)

  val float_range : float -> float -> float
  (** [float_range low high] draws a float in the closed interval from [low] to [high]
      for ordered finite endpoints with a finite difference and a generator in its
      documented state range. *)

  val char : unit -> char
  (** [char ()] returns a character with code in [0] through [255]. *)

  val int : int -> int
  (** [int high] draws an integer between [0] inclusive and [high] exclusive. [high] must be
      positive and representable as a signed 32-bit integer. *)
end

module Random_for_tests : Random
(** A 32-bit xorshift generator. Every [init] seed starts from a nonzero state. Seeds congruent to
    [-1] modulo [2^32] share a fixed starting state. *)

module Random_for_dummy_tests : Random
(** A counter in place of a generator. Seeds in [-1] through [9998] start a cycle of raw draws
    from [1] through [9999], wrapping at [10000]. *)
