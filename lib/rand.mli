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

(** A 32-bit xorshift generator. Every seed starts from a nonzero state. Seeds congruent to
    [-1] modulo [2^32] share a fixed starting state. *)
module Random_for_tests : sig
  include Random
  (** These draw from the shared state. When several domains or threads do so at the same time,
      each draw advances the state once, and timing decides who gets which draw. *)

  (** Draws from an explicit state, with the contracts of their namesakes in {!Random}. *)
  module State : sig
    type t

    val float_range : t -> float -> float -> float
    val char : t -> char
    val int : t -> int -> int
  end

  val with_seed : int option -> (State.t -> 'a) -> 'a
  (** [with_seed (Some seed) f] applies [f] to a state of its own, which gives the draws that
      follow [init seed] whatever else draws meanwhile. When [f] returns or raises, the shared
      state is set to where [f] left its own, so later draws from the shared state continue the
      sequence of [seed]. [with_seed None f] applies [f] to the shared state. *)
end

module Random_for_dummy_tests : Random
(** A counter in place of a generator. Seeds in [-1] through [9998] start a cycle of raw draws
    from [1] through [9999], wrapping at [10000]. *)
