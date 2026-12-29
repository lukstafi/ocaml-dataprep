module Random = Dataprep__Rand.Random_for_tests
module Half_moons = Dataprep.Half_moons

let check_float_range seed draws () =
  Random.init seed;
  let low = -0.1 and high = 0.1 in
  let below_midpoint = ref false and above_midpoint = ref false in
  for _ = 1 to draws do
    let value = Random.float_range low high in
    if not (low <= value && value <= high) then
      failwith (Printf.sprintf "draw %.17g outside [%g, %g]" value low high);
    if value < 0. then below_midpoint := true;
    if value > 0. then above_midpoint := true
  done;
  if not (!below_midpoint && !above_midpoint) then failwith "both halves must be sampled"

let int_draws seed count =
  Random.init seed;
  List.init count (fun _ -> Random.int 10000)

let check_int_sequences () =
  List.iter
    (fun (seed, expected) ->
      if int_draws seed (List.length expected) <> expected then
        failwith (Printf.sprintf "integer sequence changed for seed %d" seed))
    [ 0, [ 369; 4689; 1835; 9695; 8063; 5504 ]; 5, [ 2214; 6614; 2950; 6310; 2030; 1396 ] ]

let check_wrapped_seed () =
  if Sys.int_size > 32 then (
    let alias = Int64.to_int 4_294_967_295L in
    if int_draws alias 32 <> int_draws (-1) 32 then
      failwith "the 32-bit alias of seed -1 must give the same sequence")

let check_interleaved () =
  let count = 32 in
  let draws_5 = ref [] and draws_0 = ref [] in
  Random.with_seed (Some 5) (fun state_5 ->
      Random.with_seed (Some 0) (fun state_0 ->
          for _ = 1 to count do
            draws_5 := Random.State.int state_5 10000 :: !draws_5;
            draws_0 := Random.State.int state_0 10000 :: !draws_0
          done));
  if List.rev !draws_5 <> int_draws 5 count || List.rev !draws_0 <> int_draws 0 count then
    failwith "interleaved seeded calls must draw what each draws alone"

let check_shared_continues () =
  let draw state = Random.State.int state 10000 in
  let first = Random.with_seed (Some 5) draw in
  let second = Random.with_seed None draw in
  (try Random.with_seed (Some 0) (fun state -> ignore (draw state); raise Exit) with Exit -> ());
  let after_exception = Random.int 10000 in
  if [ first; second ] <> int_draws 5 2 || after_exception <> List.nth (int_draws 0 2) 1 then
    failwith "unseeded draws must continue from the last seeded call"

let check_char () =
  Random.init 5;
  for _ = 1 to 10_000 do
    ignore (Random.char ())
  done

let check_int () =
  (* This seed fits in a 31-bit OCaml int and reaches Int32.min_int on draw four. *)
  Random.init 335508365;
  let high = 10000 in
  for _ = 1 to 3 do
    ignore (Random.int high)
  done;
  let value = Random.int high in
  if not (0 <= value && value < high) then
    failwith (Printf.sprintf "draw %d outside [0, %d)" value high)

let check_half_moons () =
  let len = 128 and noise_range = 0.1 in
  let generate noise_range =
    let config = Half_moons.Config.{ noise_range; seed = Some 5 } in
    let coordinates, _ = Half_moons.generate ~config ~len () in
    Bigarray.array2_of_genarray coordinates
  in
  let clean = generate 0. and noisy = generate noise_range in
  (* The coordinates and their difference are rounded independently. *)
  let limit = noise_range +. 1e-12 in
  for moon = 0 to 1 do
    for axis = 0 to 1 do
      let below_moon = ref false and above_moon = ref false in
      for sample = 0 to len - 1 do
        let row = (2 * sample) + moon in
        let delta = noisy.{row, axis} -. clean.{row, axis} in
        if not (abs_float delta <= limit) then
          failwith (Printf.sprintf "noise %.17g at row %d, axis %d exceeds %g"
                      delta row axis noise_range);
        if delta < 0. then below_moon := true;
        if delta > 0. then above_moon := true
      done;
      if not (!below_moon && !above_moon) then
        failwith (Printf.sprintf "moon %d, axis %d needs noise of both signs" moon axis)
    done
  done

let () =
  let failed = ref false in
  List.iter
    (fun (name, check) ->
      try check () with exn ->
        failed := true;
        Printf.eprintf "FAIL %s: %s\n" name (Printexc.to_string exn))
    [ "float_range", check_float_range 5 100_000;
      "float_range with seed -1", check_float_range (-1) 32;
      "wrapped seed", check_wrapped_seed; "integer sequences", check_int_sequences;
      "interleaved seeded calls", check_interleaved;
      "shared state", check_shared_continues;
      "char", check_char; "int", check_int; "Half_moons", check_half_moons ];
  if !failed then exit 1
