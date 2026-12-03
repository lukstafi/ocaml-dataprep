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
  (** [char ()] draws a character. *)

  val int : int -> int
  (** [int high] draws an integer between [0] inclusive and [high] exclusive. *)
end

module Random_for_tests : Random
(** A 32-bit xorshift generator whose raw draws are signed.

    [float_range low high] therefore lies between [low -. (high -. low)] and [high], not between
    [low] and [high], and [char ()] raises [Invalid_argument] on a negative draw. [int] takes the
    absolute value and is within its bounds. *)

module Random_for_dummy_tests : Random
(** A counter in place of a generator: successive draws are consecutive values, wrapping at 10000.
    [float_range low high] lies between [low] and [high]. *)
