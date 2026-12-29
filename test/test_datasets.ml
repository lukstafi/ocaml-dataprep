open Bigarray
open Dataprep

let check_dims name expected array =
  let show dims = String.concat " x " (List.map string_of_int (Array.to_list dims)) in
  let actual = Genarray.dims array in
  if actual <> expected then
    failwith (Printf.sprintf "%s shape: expected %s, got %s" name (show expected) (show actual))

let with_temp_dir f =
  let dir = Filename.temp_dir "dataprep-" "" in
  Fun.protect ~finally:(fun () -> Unix.rmdir dir) (fun () -> f dir)

let with_in_dir dir f =
  let cwd = Sys.getcwd () in
  Unix.chdir dir;
  Fun.protect ~finally:(fun () -> Unix.chdir cwd) f

let with_fixture dir bytes f =
  let path, output = Filename.open_temp_file ~temp_dir:dir ~mode:[ Open_binary ] "fixture-" ".bin" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
      Fun.protect ~finally:(fun () -> close_out output) (fun () -> output_bytes output bytes);
      f path)

let expect_failure prefix f =
  match f () with
  | _ -> failwith ("accepted malformed input expected to fail with: " ^ prefix)
  | exception Failure message when String.starts_with ~prefix message -> ()

let idx header payload =
  let offset = 4 * List.length header in
  let bytes = Bytes.create (offset + List.length payload) in
  List.iteri (fun i value -> Bytes.set_int32_be bytes (4 * i) (Int32.of_int value)) header;
  List.iteri (fun i value -> Bytes.set_uint8 bytes (offset + i) value) payload;
  bytes

let check_mnist () =
  with_temp_dir (fun dir ->
      let open Mnist.For_tests in
      let pixels = [ 13; 255; 137; 42; 8; 101; 230; 50; 74; 99; 151; 27 ] in
      with_fixture dir (idx [ 2051; 2; 2; 3 ] pixels) (fun path ->
          let images = read_images path in
          check_dims "IDX images" [| 2; 2; 3 |] images;
          List.iteri
            (fun i expected ->
              let image = i / 6 and row = (i mod 6) / 3 and col = i mod 3 in
              let actual = Genarray.get images [| image; row; col |] in
              if actual <> expected then
                failwith (Printf.sprintf "IDX pixel [%d,%d,%d]: expected %d, got %d"
                            image row col expected actual))
            pixels);
      with_fixture dir (idx [ 2049; 2 ] [ 9; 4 ]) (fun path ->
          let labels = read_labels path in
          check_dims "IDX labels" [| 2 |] labels;
          if Genarray.get labels [| 0 |] <> 9 || Genarray.get labels [| 1 |] <> 4 then
            failwith "incorrect IDX labels");
      with_fixture dir (idx [ 2049; 2; 2; 3 ] pixels) (fun path ->
          expect_failure "Invalid magic number" (fun () -> read_images path));
      with_fixture dir (idx [ 2051; 2; 2; 3 ] [ 13 ]) (fun path ->
          expect_failure ("File " ^ path ^ " has unexpected length:") (fun () -> read_images path));
      with_fixture dir (idx [ 2051; 2 ] [ 9; 4 ]) (fun path ->
          expect_failure "Invalid magic number" (fun () -> read_labels path));
      with_fixture dir (idx [ 2049; 2 ] [ 9 ]) (fun path ->
          expect_failure ("File " ^ path ^ " has unexpected length:") (fun () -> read_labels path)))

let check_short_idx_headers () =
  with_temp_dir (fun dir ->
      let open Mnist.For_tests in
      let check read bytes =
        with_fixture dir bytes (fun path ->
            expect_failure ("File " ^ path ^ " has a short IDX header:") (fun () -> read path))
      in
      check read_images (Bytes.create 3);
      check read_images (idx [ 2051; 2; 28 ] []);
      check read_labels (idx [ 2049 ] []))

let check_gzip_publish () =
  with_temp_dir (fun dir ->
      (* One gzip member containing 8192 'X' bytes, more than one decompression buffer. *)
      let gzip = Bytes.of_string
          "\031\139\008\000\000\000\000\000\002\255\237\193\001\013\000\000\000\194\160\154\
           \239\159\196\028\110\064\001\000\000\000\000\000\000\000\239\006\220\088\115\045\
           \000\032\000\000"
      in
      let truncated = Bytes.sub gzip 0 (Bytes.length gzip - 1) in
      with_fixture dir truncated (fun gz_path ->
          let target_path = Filename.concat dir "unpacked" in
          let decompress () = Dataset_utils.ensure_decompressed_gz ~gz_path ~target_path in
          Fun.protect
            ~finally:(fun () ->
              Array.iter
                (fun name -> if name <> Filename.basename gz_path then
                    Sys.remove (Filename.concat dir name))
                (Sys.readdir dir))
            (fun () ->
              expect_failure ("Gzip error for " ^ gz_path ^ ":") decompress;
              if Sys.readdir dir <> [| Filename.basename gz_path |] then
                failwith "truncated gzip left an output file";
              Out_channel.with_open_bin gz_path (fun oc -> output_bytes oc gzip);
              if not (decompress ()) then failwith "retry did not decompress the repaired gzip";
              if In_channel.with_open_bin target_path In_channel.input_all <> String.make 8192 'X'
              then failwith "incorrect decompressed bytes")))

let check_gzip_destination () =
  with_temp_dir (fun dir ->
      expect_failure ("Decompression target " ^ dir ^ " is not a regular file") (fun () ->
          Dataset_utils.ensure_decompressed_gz ~gz_path:(Filename.concat dir "absent.gz")
            ~target_path:dir))

let check_gzip_symlink () =
  if not Sys.win32 then
    with_temp_dir (fun dir ->
        with_fixture dir (Bytes.of_string "cached") (fun cached ->
            let gz_path = Filename.concat dir "absent.gz" in
            let target_path = Filename.concat dir "linked-cache" in
            Unix.symlink cached target_path;
            Fun.protect ~finally:(fun () -> Sys.remove target_path) (fun () ->
                if not (Dataset_utils.ensure_decompressed_gz ~gz_path ~target_path) then
                  failwith "gzip helper did not reuse the linked cache")))

let check_cifar10 () =
  with_temp_dir (fun dir ->
      let record_size = 1 + (3 * 32 * 32) in
      let pixel image row col channel =
        (1 + (image * 37) + (row * 11) + col + (channel * 59)) mod 256
      in
      let classes = [| 8; 3 |] in
      let batch = Bytes.create (Array.length classes * record_size) in
      Array.iteri
        (fun image label ->
          let base = image * record_size in
          Bytes.set_uint8 batch base label;
          for channel = 0 to 2 do
            for row = 0 to 31 do
              for col = 0 to 31 do
                let offset = base + 1 + (channel * 1024) + (row * 32) + col in
                Bytes.set_uint8 batch offset (pixel image row col channel)
              done
            done
          done)
        classes;
      let read = Cifar10.For_tests.read_cifar_batch in
      with_fixture dir batch (fun path ->
          let images, labels = read path in
          check_dims "CIFAR-10 images" [| 2; 32; 32; 3 |] images;
          check_dims "CIFAR-10 labels" [| 2 |] labels;
          Array.iteri
            (fun image expected ->
              if Genarray.get labels [| image |] <> expected then
                failwith (Printf.sprintf "incorrect CIFAR-10 label at image %d" image);
              for row = 0 to 31 do
                for col = 0 to 31 do
                  for channel = 0 to 2 do
                    let expected = pixel image row col channel in
                    let actual = Genarray.get images [| image; row; col; channel |] in
                    if actual <> expected then
                      failwith (Printf.sprintf "CIFAR-10 pixel [%d,%d,%d,%d]: expected %d, got %d"
                                  image row col channel expected actual)
                  done
                done
              done)
            classes);
      with_fixture dir (Bytes.sub batch 0 (Bytes.length batch - 1)) (fun path ->
          expect_failure ("File " ^ path ^ " has unexpected size") (fun () -> read path)))

let cifar10_batch_names =
  List.init 5 (fun i -> Printf.sprintf "data_batch_%d.bin" (i + 1)) @ [ "test_batch.bin" ]

let write_cifar10_batches ~records_in_batch dataset_dir =
  List.iteri
    (fun batch name ->
      let count = records_in_batch name in
      let bytes = Bytes.make (3073 * count) '\000' in
      for record = 0 to count - 1 do
        let offset = 3073 * record in
        Bytes.set_uint8 bytes offset ((batch + record) mod 10);
        Bytes.set_uint8 bytes (offset + 1) (1 + (2 * batch) + record)
      done;
      Out_channel.with_open_bin (Filename.concat dataset_dir name) (fun oc ->
          output_bytes oc bytes))
    cifar10_batch_names

let with_cifar10_cache ~records_in_batch f =
  with_temp_dir (fun dataset_dir ->
      let path name = Filename.concat dataset_dir name in
      Fun.protect
        ~finally:(fun () ->
          List.iter (fun name -> if Sys.file_exists (path name) then Sys.remove (path name))
            cifar10_batch_names)
        (fun () ->
          write_cifar10_batches ~records_in_batch dataset_dir;
          f dataset_dir))

let check_cifar_count batch_name () =
  let records_in_batch name = if name = batch_name then 1 else 2 in
  with_cifar10_cache ~records_in_batch (fun dataset_dir ->
      let path = Filename.concat dataset_dir batch_name in
      expect_failure (Printf.sprintf "File %s: expected 2 records, found 1" path)
        (fun () -> Cifar10.For_tests.load_batches ~dataset_dir ~records_per_batch:2))

(* What [write_cifar10_batches] writes with two records in each batch. *)
let check_cifar_records (train, test) =
  let check batches first_batch (images, labels) =
    let count = 2 * batches in
    check_dims "CIFAR-10 assembled images" [| count; 32; 32; 3 |] images;
    check_dims "CIFAR-10 assembled labels" [| count |] labels;
    for row = 0 to count - 1 do
      let batch = first_batch + (row / 2) and record = row mod 2 in
      if Genarray.get labels [| row |] <> (batch + record) mod 10
         || Genarray.get images [| row; 0; 0; 0 |] <> 1 + (2 * batch) + record
      then failwith (Printf.sprintf "wrong CIFAR-10 record %d from batch %d" record batch)
    done
  in
  check 5 0 train;
  check 1 5 test

let check_cifar_batch_order () =
  with_cifar10_cache ~records_in_batch:(fun _ -> 2) (fun dataset_dir ->
      check_cifar_records (Cifar10.For_tests.load_batches ~dataset_dir ~records_per_batch:2))

let rec remove_tree path =
  if (Unix.lstat path).st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

(* A cache directory below the current one: a tar that is not the one of Windows reads the colon of
   an absolute path there as a host name. *)
let with_cifar_cache_dir f =
  let cache_dir = Filename.temp_dir ~temp_dir:Filename.current_dir_name "cifar-" "" in
  Fun.protect ~finally:(fun () -> remove_tree cache_dir) (fun () -> f cache_dir)

let cifar_dir_name = "cifar-10-batches-bin"
let cifar_archive_name = "cifar-10-binary.tar.gz"

let write_cifar_dir ?(records_in_batch = fun _ -> 2) parent =
  let dir = Filename.concat parent cifar_dir_name in
  Unix.mkdir dir 0o755;
  write_cifar10_batches ~records_in_batch dir;
  dir

(* Moves what has the name of the directory into the archive. *)
let archive_cifar_entry cache_dir =
  let archive_path = Filename.concat cache_dir cifar_archive_name in
  let command =
    Filename.quote_command "tar" [ "-czf"; archive_path; "-C"; cache_dir; cifar_dir_name ]
  in
  if Unix.system command <> Unix.WEXITED 0 then failwith "cannot create the CIFAR-10 archive";
  remove_tree (Filename.concat cache_dir cifar_dir_name)

(* Leaves only the archive in [cache_dir]. [damage] edits the directory before it is archived. *)
let write_cifar_archive ?(damage = ignore) cache_dir =
  damage (write_cifar_dir cache_dir);
  archive_cifar_entry cache_dir

let load_cifar cache_dir = Cifar10.For_tests.load_from ~cache_dir ~records_per_batch:2

let sorted_entries dir = List.sort compare (Array.to_list (Sys.readdir dir))

let check_entries cache_dir expected =
  let actual = sorted_entries cache_dir in
  if actual <> List.sort compare expected then
    failwith ("unexpected cache entries: " ^ String.concat ", " actual)

let check_cifar_interrupted () =
  with_cifar_cache_dir (fun cache_dir ->
      let archive_path = Filename.concat cache_dir cifar_archive_name in
      (* The archive has the batch that was the sign of a complete cache, and lacks another. *)
      write_cifar_archive cache_dir
        ~damage:(fun dir -> Sys.remove (Filename.concat dir "data_batch_5.bin"));
      expect_failure (Printf.sprintf "The archive %s is incomplete: data_batch_5.bin" archive_path)
        (fun () -> load_cifar cache_dir);
      check_entries cache_dir [ cifar_archive_name ];
      write_cifar_archive cache_dir;
      let archive = In_channel.with_open_bin archive_path In_channel.input_all in
      Out_channel.with_open_bin archive_path (fun oc ->
          output_substring oc archive 0 (String.length archive / 2));
      expect_failure ("Archive extraction failed for " ^ archive_path) (fun () ->
          load_cifar cache_dir);
      check_entries cache_dir [ cifar_archive_name ];
      (* A killed process leaves its temporary directory. *)
      let leftover = "dataprep-killed.part" in
      Unix.mkdir (Filename.concat cache_dir leftover) 0o700;
      ignore (write_cifar_dir (Filename.concat cache_dir leftover) ~records_in_batch:(fun _ -> 1));
      write_cifar_archive cache_dir;
      check_cifar_records (load_cifar cache_dir);
      check_entries cache_dir [ cifar_archive_name; cifar_dir_name; leftover ])

let read_file path = In_channel.with_open_bin path In_channel.input_all
let write_file path contents =
  Out_channel.with_open_bin path (fun oc -> output_string oc contents)

let check_cifar_existing_cache () =
  with_cifar_cache_dir (fun cache_dir ->
      let dir = write_cifar_dir cache_dir in
      let path name = Filename.concat dir name in
      let archive_path = Filename.concat cache_dir cifar_archive_name in
      write_file (path "notes.txt") "mine";
      write_file archive_path "not an archive";
      let unchanged f =
        let snapshot () =
          ( sorted_entries cache_dir, read_file archive_path,
            List.map (fun name -> (name, read_file (path name))) (sorted_entries dir) )
        in
        let before = snapshot () in
        f ();
        if snapshot () <> before then failwith "an existing CIFAR-10 cache was changed"
      in
      unchanged (fun () -> check_cifar_records (load_cifar cache_dir));
      let refused reason =
        unchanged (fun () ->
            expect_failure
              (Printf.sprintf "The cached %s is incomplete: %s" dir reason)
              (fun () -> load_cifar cache_dir))
      in
      write_file (path "data_batch_3.bin") (String.make 3073 '\000');
      refused "data_batch_3.bin has 3073 bytes instead of 6146";
      Sys.remove (path "data_batch_3.bin");
      refused "data_batch_3.bin: ")

let extract_cifar ~check cache_dir =
  Dataset_utils.ensure_extracted_dir ~url:"file:///absent"
    ~archive_path:(Filename.concat cache_dir cifar_archive_name)
    ~target_dir:(Filename.concat cache_dir cifar_dir_name)
    ~check

(* [check] is called on the extracted directory just before the rename, so it stands for another
   process that takes the name at the last moment. *)
let check_extraction_race () =
  let race ~winner_records =
    with_cifar_cache_dir (fun cache_dir ->
        write_cifar_archive cache_dir;
        let target_dir = Filename.concat cache_dir cifar_dir_name in
        let batch dir = Filename.concat dir "test_batch.bin" in
        let check dir =
          if dir <> target_dir then
            ignore (write_cifar_dir cache_dir ~records_in_batch:(fun _ -> winner_records));
          if (Unix.stat (batch dir)).st_size mod 6146 = 0 then Ok () else Error "short batch"
        in
        let finally () =
          check_entries cache_dir [ cifar_archive_name; cifar_dir_name ];
          if (Unix.stat (batch target_dir)).st_size <> 3073 * winner_records then
            failwith "the directory of the other process was replaced"
        in
        match extract_cifar ~check cache_dir with
        | () -> finally ()
        | exception exn -> finally (); raise exn)
  in
  race ~winner_records:4;
  expect_failure "Cannot move the extracted files to " (fun () -> race ~winner_records:1)

(* The contents callback accepts everything here, so only the kind can be the reason to refuse. *)
let check_extraction_kinds () =
  let accept _ = Ok () in
  let with_target f =
    with_cifar_cache_dir (fun cache_dir -> f cache_dir (Filename.concat cache_dir cifar_dir_name))
  in
  let refused ?(check = accept) cache_dir message =
    expect_failure message (fun () -> extract_cifar ~check cache_dir)
  in
  let check_mine target =
    if read_file target <> "mine" then failwith "a file with the name of the cache was changed"
  in
  let cached target = Printf.sprintf "The cached %s is incomplete: " target in
  with_target (fun cache_dir target ->
      write_file target "mine";
      refused cache_dir (cached target ^ "it is not a directory");
      check_mine target);
  with_target (fun cache_dir target ->
      write_cifar_archive cache_dir;
      refused cache_dir "Cannot move the extracted files to "
        ~check:(fun _ -> write_file target "mine"; Ok ());
      check_mine target;
      check_entries cache_dir [ cifar_archive_name; cifar_dir_name ]);
  let refused_archive cache_dir target =
    archive_cifar_entry cache_dir;
    refused cache_dir
      (Printf.sprintf "The archive %s is incomplete: it is not a directory"
         (Filename.concat cache_dir cifar_archive_name));
    if Sys.file_exists target then failwith "an archived non-directory was published"
  in
  with_target (fun cache_dir target ->
      write_file target "mine";
      refused_archive cache_dir target);
  if not Sys.win32 then (
    with_target (fun cache_dir target ->
        Unix.symlink "." target;
        refused_archive cache_dir target);
    with_target (fun cache_dir target ->
        Unix.symlink "absent" target;
        refused cache_dir (cached target);
        if Unix.readlink target <> "absent" then failwith "a dangling symlink was changed");
    with_target (fun cache_dir target ->
        Unix.symlink "." target;
        extract_cifar ~check:accept cache_dir;
        if Unix.readlink target <> "." then failwith "a linked cache was replaced"))

type 'kind generated = (float, 'kind, c_layout) Genarray.t * (float, 'kind, c_layout) Genarray.t

let check_half_moons () =
  let config = Half_moons.Config.{ default with seed = Some 5 } in
  let len = 3 in
  let check (coordinates, labels) =
    check_dims "half moons coordinates" [| 2 * len; 2 |] coordinates;
    check_dims "half moons labels" [| 2 * len; 1 |] labels;
    for row = 0 to (2 * len) - 1 do
      let expected = if row mod 2 = 0 then 1. else -1. in
      if Genarray.get labels [| row; 0 |] <> expected then
        failwith (Printf.sprintf "incorrect half moons label at row %d" row)
    done
  in
  check (Half_moons.generate ~config ~len () : float64_elt generated);
  check (Half_moons.generate_single_prec ~config ~len () : float32_elt generated)

let check_circles () =
  let config =
    Circles.Config.{ image_size = 9; max_radius = 3; min_radius = 1; max_circles = 4;
                      seed = Some 5 }
  in
  let len = 16 in
  let check (images, labels) =
    check_dims "circles images" [| len; config.image_size; config.image_size; 1 |] images;
    check_dims "circles labels" [| len; 1 |] labels;
    for image = 0 to len - 1 do
      let count = Genarray.get labels [| image; 0 |] in
      if not (1. <= count && count <= float_of_int config.max_circles && count = floor count) then
        failwith (Printf.sprintf "invalid circle count %g at image %d" count image)
    done
  in
  check (Circles.generate ~config ~len () : float64_elt generated);
  check (Circles.generate_single_prec ~config ~len () : float32_elt generated)

let check_unseeded () =
  let moons seed len = ignore (Half_moons.generate ~config:{ noise_range = 0.1; seed } ~len ()) in
  let circles seed len = Circles.generate ~config:{ Circles.Config.default with seed } ~len () in
  moons (Some 5) 2;
  let expected = circles None 4 in
  moons (Some 5) 1;
  moons None 1;
  if circles None 4 <> expected then
    failwith "unseeded calls must continue from the last Half_moons call";
  let images, _ = circles (Some 5) 4 in
  ignore (circles (Some 5) 2);
  let continued, _ = circles None 2 in
  if continued <> Genarray.sub_left images 2 2 then
    failwith "unseeded calls must continue from the last Circles call"

(* The overlap depends on timing, so this can miss a shared state but cannot fail without one.
   test_rand interleaves two seeded calls draw by draw. *)
let check_two_domains () =
  let moons () =
    Half_moons.generate ~config:{ noise_range = 0.1; seed = Some 5 } ~len:10_000 ()
  in
  let circles () =
    Circles.generate ~config:{ Circles.Config.default with seed = Some 0 } ~len:200 ()
  in
  let ready = Atomic.make 0 in
  let repeats generate expected () =
    Atomic.incr ready;
    while Atomic.get ready < 2 do Domain.cpu_relax () done;
    List.for_all (fun _ -> generate () = expected) (List.init 20 Fun.id)
  in
  let expected_moons = moons () and expected_circles = circles () in
  let other = Domain.spawn (repeats circles expected_circles) in
  let same_moons = repeats moons expected_moons () in
  let same_circles = Domain.join other in
  if not (same_moons && same_circles) then
    failwith "a seeded call depends on a call in another domain"

let check_names () =
  with_temp_dir (fun dir ->
      (* The parent is private too, so ../data/names.txt cannot satisfy the lookup. *)
      let work = Filename.concat dir "empty" in
      Unix.mkdir work 0o700;
      Fun.protect ~finally:(fun () -> Unix.rmdir work) (fun () ->
          with_in_dir work (fun () ->
              let names = Names.read_names () in
              match names with
              | "emma" :: "olivia" :: "ava" :: _ when List.length names = 32_033 -> ()
              | _ -> failwith "unexpected names.txt contents")))

let check_download name train_count image_size load =
  Printf.printf "Loading %s (downloads enabled)\n%!" name;
  let ((train_images, train_labels), (test_images, test_labels)) = load () in
  check_dims (name ^ " training images") (Array.append [| train_count |] image_size) train_images;
  check_dims (name ^ " training labels") [| train_count |] train_labels;
  check_dims (name ^ " test images") (Array.append [| 10_000 |] image_size) test_images;
  check_dims (name ^ " test labels") [| 10_000 |] test_labels;
  (train_labels, test_labels)

let check_cifar10_classes split expected labels =
  let counts = Array.make 10 0 in
  let labels = array1_of_genarray labels in
  for i = 0 to Array1.dim labels - 1 do
    let label = labels.{i} in
    if label >= Array.length counts then
      failwith (Printf.sprintf "CIFAR-10 %s label %d at index %d is out of range" split label i);
    counts.(label) <- counts.(label) + 1
  done;
  Array.iteri
    (fun label count ->
      if count <> expected then
        failwith (Printf.sprintf "CIFAR-10 %s class %d: expected %d labels, got %d"
                    split label expected count))
    counts

let check_mnist_download () =
  ignore (check_download "Mnist.load" 60_000 [| 28; 28 |]
            (fun () -> Mnist.load ~fashion_mnist:false))

let check_cifar10_download () =
  let train, test = check_download "Cifar10.load" 50_000 [| 32; 32; 3 |] Cifar10.load in
  check_cifar10_classes "training" 5_000 train;
  check_cifar10_classes "test" 1_000 test

let () =
  let failed = ref false in
  let run (name, check) =
    try check () with exn ->
      failed := true;
      Printf.eprintf "FAIL %s: %s\n%!" name (Printexc.to_string exn)
  in
  List.iter run
    [ "Mnist", check_mnist; "short IDX headers", check_short_idx_headers;
      "gzip publication", check_gzip_publish; "gzip destination", check_gzip_destination;
      "gzip linked cache", check_gzip_symlink;
      "Cifar10", check_cifar10; "short CIFAR training batch", check_cifar_count "data_batch_5.bin";
      "short CIFAR test batch", check_cifar_count "test_batch.bin";
      "CIFAR batch ordering", check_cifar_batch_order;
      "interrupted CIFAR extraction", check_cifar_interrupted;
      "existing CIFAR cache", check_cifar_existing_cache; "extraction race", check_extraction_race;
      "extraction kinds", check_extraction_kinds;
      "Half_moons", check_half_moons;
      "Circles", check_circles; "unseeded generators", check_unseeded;
      "generators in two domains", check_two_domains; "Names", check_names ];
  if Sys.getenv_opt "RUN_INTEGRATION_TESTS" = Some "1" then
    List.iter
      (fun (name, check) ->
        run (name, fun () -> check (); Printf.printf "PASS %s\n%!" name))
      [ "Mnist.load", check_mnist_download; "Cifar10.load", check_cifar10_download ];
  if !failed then exit 1
