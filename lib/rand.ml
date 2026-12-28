(** Random number generator library with low quality but very reliable reproducibility. *)

module type Random = sig
  val init : int -> unit
  val float_range : float -> float -> float
  val char : unit -> char
  val int : int -> int
end

module Random_for_tests : Random = struct
  let rand = ref (1l : Int32.t)

  let rand_int32 () =
    let open Int32 in
    rand := logxor !rand (shift_left !rand 13);
    rand := logxor !rand (shift_right_logical !rand 17);
    rand := logxor !rand (shift_left !rand 5);
    !rand

  let init seed =
    let state = Int32.(add (of_int seed) 1l) in
    (* Zero traps xorshift. Use a fixed starting state outside those of small seeds. *)
    rand := if Int32.equal state 0l then Int32.min_int else state

  let nonnegative_remainder bound =
    (* Reducing first avoids taking the absolute value of Int32.min_int. *)
    Int32.(abs (rem (rand_int32 ()) bound))

  let float_range low high =
    let raw = Int32.to_float (nonnegative_remainder 10000l) in
    (raw /. 10000. *. (high -. low)) +. low

  let char () = Char.chr (Int32.to_int (nonnegative_remainder 256l))
  let int high = Int32.to_int (nonnegative_remainder (Int32.of_int high))
end

module Random_for_dummy_tests : Random = struct
  let rand = ref (1l : Int32.t)

  let rand_int32 () =
    let open Int32 in
    rand := add !rand 1l;
    if equal !rand 10000l then rand := 1l;
    !rand

  let init seed = rand := Int32.(add (of_int seed) 1l)

  let float_range low high =
    let raw = Int32.(to_float @@ rand_int32 ()) in
    (raw /. 10000. *. (high -. low)) +. low

  let char () = Char.chr @@ Int32.(to_int @@ rem (rand_int32 ()) 256l)
  let int high = Int32.(to_int @@ rem (rand_int32 ()) @@ of_int high)
end
