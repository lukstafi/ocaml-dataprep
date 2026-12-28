module Random = Dataprep__Rand.Random_for_tests
module Half_moons = Dataprep.Half_moons

let check_float_range () =
  Random.init 5;
  let low = -0.1 and high = 0.1 in
  let below_midpoint = ref false and above_midpoint = ref false in
  for _ = 1 to 100_000 do
    let value = Random.float_range low high in
    if not (low <= value && value <= high) then
      failwith (Printf.sprintf "draw %.17g outside [%g, %g]" value low high);
    if value < 0. then below_midpoint := true;
    if value > 0. then above_midpoint := true
  done;
  if not (!below_midpoint && !above_midpoint) then failwith "both halves must be sampled"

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
    [ "float_range", check_float_range; "char", check_char; "int", check_int;
      "Half_moons", check_half_moons ];
  if !failed then exit 1
