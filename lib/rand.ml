(** Random number generator library with low quality but very reliable reproducibility. *)

module type Random = sig
  val init : int -> unit
  val float_range : float -> float -> float
  val char : unit -> char
  val int : int -> int
end

module Random_for_tests = struct
  module State = struct
    type t = Int32.t Atomic.t

    let next state =
      let open Int32 in
      let state = logxor state (shift_left state 13) in
      let state = logxor state (shift_right_logical state 17) in
      logxor state (shift_left state 5)

    (* The shared state can have several users at once: each successful exchange is one draw. *)
    let rec rand_int32 t =
      let current = Atomic.get t in
      let drawn = next current in
      if Atomic.compare_and_set t current drawn then drawn else rand_int32 t

    let of_seed seed =
      let state = Int32.(add (of_int seed) 1l) in
      (* Zero traps xorshift. Use a fixed starting state outside those of small seeds. *)
      if Int32.equal state 0l then Int32.min_int else state

    let nonnegative_remainder t bound =
      (* Reducing first avoids taking the absolute value of Int32.min_int. *)
      Int32.(abs (rem (rand_int32 t) bound))

    let float_range t low high =
      let raw = Int32.to_float (nonnegative_remainder t 10000l) in
      (raw /. 10000. *. (high -. low)) +. low

    let char t = Char.chr (Int32.to_int (nonnegative_remainder t 256l))
    let int t high = Int32.to_int (nonnegative_remainder t (Int32.of_int high))
  end

  let shared : State.t = Atomic.make 1l
  let init seed = Atomic.set shared (State.of_seed seed)
  let float_range low high = State.float_range shared low high
  let char () = State.char shared
  let int high = State.int shared high

  let with_seed seed f =
    match seed with
    | None -> f shared
    | Some seed ->
        let state = Atomic.make (State.of_seed seed) in
        (* Unseeded draws have always continued from the last seeded call, also a failed one. *)
        Fun.protect ~finally:(fun () -> Atomic.set shared (Atomic.get state)) (fun () -> f state)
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
