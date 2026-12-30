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
            ~target_path:dir);
      with_fixture dir Bytes.empty (fun file ->
          (* Which call fails first, and so the message, depends on the platform. *)
          expect_failure "" (fun () ->
              Dataset_utils.ensure_decompressed_gz ~gz_path:file
                ~target_path:(Filename.concat file "data"))))

(* A directory: unlike a file without read permission, root cannot read it either. *)
let check_gzip_unreadable () =
  with_temp_dir (fun dir ->
      let gz_path = Filename.concat dir "data.gz" and target_path = Filename.concat dir "data" in
      Unix.mkdir gz_path 0o755;
      Fun.protect ~finally:(fun () -> Unix.rmdir gz_path) (fun () ->
          expect_failure (Printf.sprintf "Cannot decompress %s to %s: " gz_path target_path)
            (fun () -> Dataset_utils.ensure_decompressed_gz ~gz_path ~target_path);
          if Sys.readdir dir <> [| "data.gz" |] then
            failwith "unreadable gzip left an output file"))

let check_gzip_lookup () =
  if not Sys.win32 then
    with_temp_dir (fun dir ->
        let gz_path = Filename.concat dir "data.gz" and target_path = Filename.concat dir "data" in
        let decompress () = Dataset_utils.ensure_decompressed_gz ~gz_path ~target_path in
        if decompress () then failwith "a missing gzip was found";
        Unix.symlink "data.gz" gz_path;
        Fun.protect ~finally:(fun () -> Unix.unlink gz_path) (fun () ->
            expect_failure (Printf.sprintf "Cannot decompress %s to %s: " gz_path target_path)
              decompress))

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

(* Downloads, from a server in this process on the loopback interface. *)

let with_download_dir f =
  let dir = Filename.temp_dir "dataprep-" "" in
  Fun.protect ~finally:(fun () -> remove_tree dir) (fun () -> f dir)

let capture_stdout f =
  let path, output = Filename.open_temp_file "dataprep-" ".log" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
      flush stdout;
      let saved = Unix.dup ~cloexec:true Unix.stdout in
      Unix.dup2 (Unix.descr_of_out_channel output) Unix.stdout;
      close_out output;
      Fun.protect f ~finally:(fun () ->
          flush stdout;
          Unix.dup2 saved Unix.stdout;
          Unix.close saved);
      read_file path)

(* A gzip file that is a FIFO holds the decompression in the middle, after it wrote some output.
   With [taken], another process publishes the target at that moment. *)
let check_gzip_in_progress ~taken () =
  if not Sys.win32 then
    with_download_dir (fun dir ->
        let gz_path = Filename.concat dir "data.gz" and target_path = Filename.concat dir "data" in
        (* It does not compress, so half of it is more than all buffers on the way can hold back. *)
        let random = Random.State.make [| 0 |] in
        let contents = String.init 400_000 (fun _ -> Char.chr (Random.State.int random 256)) in
        let oc = Gzip.open_out gz_path in
        Gzip.output_substring oc contents 0 (String.length contents);
        Gzip.close_out oc;
        let gzip = read_file gz_path in
        Sys.remove gz_path;
        Unix.mkfifo gz_path 0o600;
        let result = ref (Error Exit) in
        let decompress () =
          result := try Ok (Dataset_utils.ensure_decompressed_gz ~gz_path ~target_path)
                    with exn -> Error exn
        in
        let outputs () = List.filter (( <> ) "data.gz") (sorted_entries dir) in
        let written name =
          let content = Filename.concat (Filename.concat dir name) "content" in
          Sys.file_exists content && (Unix.stat content).Unix.st_size > 0
        in
        let half = String.length gzip / 2 in
        let run () =
          let thread = Thread.create decompress () in
          Fun.protect ~finally:(fun () -> Thread.join thread) (fun () ->
              Out_channel.with_open_bin gz_path (fun fifo ->
                  Out_channel.output_substring fifo gzip 0 half;
                  Out_channel.flush fifo;
                  while not (List.exists written (outputs ())) do Thread.delay 0.01 done;
                  if Sys.file_exists target_path then
                    failwith "the target has its name before the decompression is complete";
                  if taken then write_file target_path "theirs";
                  Out_channel.output_substring fifo gzip half (String.length gzip - half)))
        in
        let printed = String.split_on_char '\n' (capture_stdout run) in
        (match !result with
        | Ok true -> ()
        | Ok false -> failwith "the gzip input was not found"
        | Error exn -> raise exn);
        if read_file target_path <> if taken then "theirs" else contents then
          failwith "incorrect contents of the target";
        let reported line = List.mem line printed in
        if reported (Printf.sprintf "Decompressed to %s." target_path) = taken
           || reported (Printf.sprintf "%s already exists; keeping it." target_path) <> taken
        then failwith "wrong report of whose file the target is";
        check_entries dir [ "data"; "data.gz" ])

let send socket s =
  let rec loop pos =
    if pos < String.length s then
      loop (pos + Unix.write_substring socket s pos (String.length s - pos))
  in
  loop 0

let contains ~sub s =
  let length = String.length sub in
  let rec at pos =
    pos + length <= String.length s && (String.sub s pos length = sub || at (pos + 1))
  in
  at 0

(* Answers one connection with each of [handlers], in this order, and returns the URL. A handler is
   given the request, up to the end of its headers, and the socket. The sockets are close-on-exec: a
   child that inherits one would keep the connection of another open. *)
let serve_requests handlers =
  let listener = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind listener (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen listener 5;
  let port =
    match Unix.getsockname listener with Unix.ADDR_INET (_, port) -> port | _ -> assert false
  in
  let answer (handler, socket) =
    let buffer = Bytes.create 4096 in
    let rec read_request received =
      let length = Unix.read socket buffer 0 (Bytes.length buffer) in
      let request = received ^ Bytes.sub_string buffer 0 length in
      if length = 0 || contains ~sub:"\r\n\r\n" request then request else read_request request
    in
    (* A client that was killed resets its connection. *)
    (try
       let request = read_request "" in
       if request <> "" then handler request socket;
       Unix.shutdown socket Unix.SHUTDOWN_SEND;
       (* On Windows, closing with a request partly unread could discard what was sent. *)
       while Unix.read socket buffer 0 (Bytes.length buffer) > 0 do () done
     with Unix.Unix_error _ -> ());
    Unix.close socket
  in
  let accept_all () =
    List.iter
      (fun handler ->
        let socket, _ = Unix.accept ~cloexec:true listener in
        ignore (Thread.create answer (handler, socket)))
      handlers;
    Unix.close listener
  in
  ignore (Thread.create accept_all ());
  Printf.sprintf "http://127.0.0.1:%d/data" port

let serve handlers = serve_requests (List.map (fun handler _request -> handler) handlers)

let send_header ?(status = 200) socket length =
  send socket
    (Printf.sprintf "HTTP/1.1 %d Status\r\nContent-Length: %d\r\nConnection: close\r\n\r\n" status
       length)

(* Ends the connection without an answer, which is an error of libcurl. *)
let hang_up _socket = ()

(* Sends the first half of [contents], reports it, and waits before the second half. *)
type paused = { half_sent : Semaphore.Binary.t; resume : Semaphore.Binary.t; contents : string }

let paused fill =
  { half_sent = Semaphore.Binary.make false; resume = Semaphore.Binary.make false;
    contents = String.make 400_000 fill }

let send_paused { half_sent; resume; contents } socket =
  let half = String.length contents / 2 in
  send_header socket (String.length contents);
  send socket (String.sub contents 0 half);
  Semaphore.Binary.release half_sent;
  Semaphore.Binary.acquire resume;
  send socket (String.sub contents half (String.length contents - half))

let download_argument = "--download"
let header_argument = "--download-with-header"

(* Made up, and in the code so that no command line of the test holds it. It has what the
   configuration file of curl, a shell or Windows could take for something else. *)
let made_up_token = "made-up-token"

let made_up_header =
  "Authorization: Bearer " ^ made_up_token ^ {| "quoted" \back\\slash \n $HOME %PATH% #'end\|}

let start_download ?(argument = download_argument) ?(stdout = Unix.stdout) ?(stderr = Unix.stderr)
    url dest_path =
  Unix.create_process Sys.executable_name
    [| Sys.executable_name; argument; url; dest_path |]
    Unix.stdin stdout stderr

let check_contents what path expected =
  if read_file path <> expected then failwith (what ^ ": wrong contents of the downloaded file")

let expect_success what pid =
  if snd (Unix.waitpid [] pid) <> Unix.WEXITED 0 then failwith (what ^ ": the download failed")

(* Two processes are in the middle of the same download. The contents differ, so that a byte in the
   wrong file shows. *)
let with_two_downloads f =
  with_download_dir (fun dir ->
      let dest_path = Filename.concat dir "data" in
      let first = paused 'a' and second = paused 'b' in
      let url = serve [ send_paused first; send_paused second ] in
      let start { half_sent; _ } =
        let pid = start_download url dest_path in
        Semaphore.Binary.acquire half_sent;
        pid
      in
      let first_pid = start first in
      let second_pid = start second in
      f dir dest_path (first, first_pid) (second, second_pid))

let resume { resume; _ } = Semaphore.Binary.release resume

let check_two_finish () =
  with_two_downloads (fun dir dest_path (first, first_pid) (second, second_pid) ->
      resume first;
      expect_success "first of two" first_pid;
      check_contents "first of two" dest_path first.contents;
      (* On Windows, a file that is open cannot be replaced. *)
      In_channel.with_open_bin dest_path (fun _ ->
          resume second;
          expect_success "second of two" second_pid);
      check_contents "second of two" dest_path first.contents;
      check_entries dir [ "data" ])

let kill pid =
  Unix.kill pid Sys.sigkill;
  ignore (Unix.waitpid [] pid)

let check_one_killed () =
  let check_survivor dir dest_path contents =
    check_contents "survivor" dest_path contents;
    (* A later load finds the complete file and does not need the server. *)
    Dataset_utils.ensure_file "file:///absent" dest_path;
    match List.filter (( <> ) "data") (sorted_entries dir) with
    | [ part ] when Filename.check_suffix part ".part" -> ()
    | _ -> failwith "expected only the temporary file of the killed process beside the download"
  in
  with_two_downloads (fun dir dest_path (first, first_pid) (second, second_pid) ->
      resume first;
      expect_success "finished before the kill" first_pid;
      kill second_pid;
      resume second;
      check_survivor dir dest_path first.contents);
  with_two_downloads (fun dir dest_path (first, first_pid) (second, second_pid) ->
      kill first_pid;
      resume first;
      if Sys.file_exists dest_path then failwith "a killed download was published";
      resume second;
      expect_success "finished after the kill" second_pid;
      check_survivor dir dest_path second.contents)

let expect_system_curl_runs what expected f =
  let before = Dataset_utils.For_tests.system_curl_runs () in
  let result = f () in
  let runs = Dataset_utils.For_tests.system_curl_runs () - before in
  if runs <> expected then
    failwith (Printf.sprintf "%s: expected %d runs of the system curl, got %d" what expected runs);
  result

let stall_seconds = 2

(* The curl package does not promise the command. Windows has it as a part of the system. *)
let has_system_curl =
  lazy
    (Sys.win32
    || Unix.system "command -v curl >/dev/null" = Unix.WEXITED 0
    || (print_endline "SKIP downloads with the system curl: no curl command"; false))

(* Longer in total than [stall_seconds], with no pause that long. *)
let check_steady_server () =
  let chunk = String.make 5_000 's' and chunks = 8 in
  let steady socket =
    send_header socket (chunks * String.length chunk);
    for _ = 1 to chunks do
      Thread.delay 0.5;
      send socket chunk
    done
  in
  let check what handlers =
    with_download_dir (fun dir ->
        let dest_path = Filename.concat dir "data" in
        expect_system_curl_runs what (List.length handlers - 1) (fun () ->
            Dataset_utils.For_tests.download_file ~stall_seconds (serve handlers) dest_path);
        check_contents what dest_path (String.concat "" (List.init chunks (fun _ -> chunk)));
        check_entries dir [ "data" ])
  in
  check "steady server, library" [ steady ];
  if Lazy.force has_system_curl then
    with_download_dir (fun curl_home ->
        (* Settings of the user that would end the transfer, or write it to another file. *)
        write_file (Filename.concat curl_home ".curlrc") "max-time = 1\nno-clobber\n";
        let previous = Option.value (Sys.getenv_opt "CURL_HOME") ~default:"" in
        Unix.putenv "CURL_HOME" curl_home;
        Fun.protect ~finally:(fun () -> Unix.putenv "CURL_HOME" previous) (fun () ->
            check "steady server, system curl" [ hang_up; steady ]))

let check_stalled_server () =
  with_download_dir (fun dir ->
      let finished = Semaphore.Binary.make false in
      let stalled = Atomic.make 0 in
      let stall socket =
        send_header socket 1_000_000;
        send socket "start";
        Atomic.incr stalled;
        Semaphore.Binary.acquire finished;
        Semaphore.Binary.release finished
      in
      let url = serve [ stall; stall ] in
      Fun.protect ~finally:(fun () -> Semaphore.Binary.release finished) (fun () ->
          expect_failure ("Failed to download " ^ url) (fun () ->
              Dataset_utils.For_tests.download_file ~stall_seconds url
                (Filename.concat dir "data")));
      let attempts = if Lazy.force has_system_curl then 2 else 1 in
      if Atomic.get stalled <> attempts then
        failwith (Printf.sprintf "expected %d attempts to reach the server" attempts);
      check_entries dir [])

(* The command lines of the processes of this machine, as another user could list them. *)
let command_lines () =
  let args =
    if Sys.win32 then
      [| "powershell.exe"; "-NoProfile"; "-Command";
         "Get-CimInstance Win32_Process | ForEach-Object { $_.CommandLine }" |]
    else [| "ps"; "-A"; "-ww"; "-o"; "args=" |]
  in
  let ic = Unix.open_process_args_in args.(0) args in
  let lines = In_channel.input_all ic in
  if Unix.close_process_in ic <> Unix.WEXITED 0 then failwith "cannot list the processes";
  String.split_on_char '\n' lines

(* The library's attempt gets no answer, so that the system curl sends the header. *)
let check_header_of_system_curl () =
  if Lazy.force has_system_curl then
    with_download_dir (fun dir ->
        let requests = ref [] and listed = ref (Ok []) in
        let record answer request socket =
          requests := request :: !requests;
          answer socket
        in
        let answer socket =
          (listed := try Ok (command_lines ()) with exn -> Error exn);
          send_header socket 4;
          send socket "data"
        in
        let download name handlers =
          requests := [];
          let url = serve_requests (List.map record handlers) in
          let output_path = Filename.concat dir (name ^ ".log") in
          let output = Unix.openfile output_path [ O_WRONLY; O_CREAT; O_CLOEXEC ] 0o600 in
          let pid =
            Fun.protect ~finally:(fun () -> Unix.close output) (fun () ->
                start_download ~argument:header_argument ~stdout:output ~stderr:output url
                  (Filename.concat dir name))
          in
          let status = snd (Unix.waitpid [] pid) in
          if List.length !requests <> 2 then failwith (name ^ ": expected two requests");
          if not (List.for_all (contains ~sub:("\r\n" ^ made_up_header ^ "\r\n")) !requests) then
            failwith (name ^ ": the header did not arrive unchanged");
          let printed = read_file output_path in
          if not (contains ~sub:"retrying with the system curl" printed) then
            failwith (name ^ ": the output was not captured");
          if contains ~sub:made_up_token printed then failwith (name ^ ": the token was printed");
          (url, printed, status)
        in
        let url, _, status = download "data" [ hang_up; answer ] in
        if status <> Unix.WEXITED 0 then failwith "the download with a header failed";
        check_contents "with a header" (Filename.concat dir "data") "data";
        (match !listed with
        | Error exn ->
            Printf.printf "SKIP command line of the system curl: %s\n%!" (Printexc.to_string exn)
        | Ok lines ->
            (* The other processes are not this test's to judge, nor to print. *)
            let lines = List.filter (contains ~sub:url) lines in
            if not (List.exists (contains ~sub:"--speed-limit") lines) then
              failwith "the system curl is not among the processes";
            if List.exists (contains ~sub:made_up_token) lines then
              failwith "the token is on a command line";
            print_endline "PASS command line of the system curl");
        let url, printed, status = download "unanswered" [ hang_up; hang_up ] in
        if status = Unix.WEXITED 0 then failwith "an unanswered download succeeded";
        if not (contains ~sub:("Failed to download " ^ url) printed) then
          failwith "the error was not captured";
        check_entries dir [ "data"; "data.log"; "unanswered.log" ])

(* The system curl cannot help after any of these, and must not send the header again. *)
let check_final_errors () =
  with_download_dir (fun dir ->
      let check ?(url_of_server = Fun.id) what expected answer =
        let requests = Atomic.make 0 in
        let handler socket =
          Atomic.incr requests;
          answer socket
        in
        (* More than the library and the system curl ask for when they are redirected. *)
        let url = url_of_server (serve (List.init 100 (fun _ -> handler))) in
        expect_system_curl_runs what 0 (fun () ->
            match
              Dataset_utils.download_file_with_headers ~headers:[ made_up_header ] url
                (Filename.concat dir "data")
            with
            | () -> failwith (what ^ ": the download succeeded")
            | exception Failure message ->
                if not (String.starts_with ~prefix:("Failed to download " ^ url ^ ": " ^ expected)
                          message)
                then failwith (Printf.sprintf "%s: wrong error: %s" what message));
        check_entries dir [];
        Atomic.get requests
      in
      let check_status ?(length = 0) status =
        let answer socket = send_header ~status socket length in
        let what = Printf.sprintf "HTTP %d, %d bytes missing" status length in
        if check what (Printf.sprintf "HTTP Error: %d" status) answer <> 1 then
          failwith (what ^ ": expected one request")
      in
      List.iter check_status [ 401; 403; 404; 500; 503 ];
      check_status ~length:10 401;
      let redirect socket =
        send socket
          "HTTP/1.1 302 Found\r\nLocation: /data\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
      in
      ignore (check "redirect loop" "Curl error: " redirect);
      (* The proxy refuses the CONNECT request, so that the server of the URL is never asked. *)
      let previous = Option.value (Sys.getenv_opt "https_proxy") ~default:"" in
      let url_of_server proxy =
        Unix.putenv "https_proxy" proxy;
        "https://dataprep.invalid/data"
      in
      Fun.protect ~finally:(fun () -> Unix.putenv "https_proxy" previous) (fun () ->
          let refuse socket = send_header ~status:403 socket 0 in
          if check ~url_of_server "proxy" "HTTP Error: 403 from the proxy" refuse <> 1 then
            failwith "proxy: expected one request"))

(* The server refuses each request, so that no tokenizer is needed. *)
let check_tokenizer_token () =
  with_download_dir (fun cache_dir ->
      let check what ~variable ?auth_token expected =
        let requests = ref [] in
        let refuse request socket =
          requests := request :: !requests;
          send_header ~status:401 socket 0
        in
        let server = serve_requests [ refuse ] in
        Unix.putenv "HF_TOKEN" variable;
        expect_failure "Failed to download " (fun () ->
            Bpe.For_tests.from_pretrained ~server ~cache_dir ?auth_token "made-up/model");
        let is_authorization line =
          String.starts_with ~prefix:"authorization:" (String.lowercase_ascii line)
        in
        match !requests with
        | [ request ] ->
            let lines = String.split_on_char '\n' request |> List.filter is_authorization in
            let expected =
              Option.to_list (Option.map (Printf.sprintf "Authorization: Bearer %s\r") expected)
            in
            if lines <> expected then failwith (what ^ ": wrong Authorization header")
        | _ -> failwith (what ^ ": expected one request")
      in
      let previous = Option.value (Sys.getenv_opt "HF_TOKEN") ~default:"" in
      Fun.protect ~finally:(fun () -> Unix.putenv "HF_TOKEN" previous) (fun () ->
          check "empty variable" ~variable:"" None;
          check "variable" ~variable:made_up_token (Some made_up_token);
          check "empty argument" ~variable:made_up_token ~auth_token:"" None;
          check "argument" ~variable:"" ~auth_token:made_up_token (Some made_up_token)))

(* The limit on the size of a file stands for a full disk. It would also hold for the output of the
   download, if that were a file. *)
let check_full_disk () =
  if not Sys.win32 then
    with_download_dir (fun dir ->
        let check what expected answer =
          let requests = Atomic.make 0 in
          let answer socket =
            Atomic.incr requests;
            answer socket
          in
          let limited = {|trap "" XFSZ; ulimit -f 1; exec "$@" 2>&1|} in
          let ic =
            Unix.open_process_args_in "sh"
              [| "sh"; "-c"; limited; "sh"; Sys.executable_name; download_argument;
                 serve [ answer; answer ]; Filename.concat dir "data" |]
          in
          let printed = In_channel.input_all ic in
          if Unix.close_process_in ic = Unix.WEXITED 0 then failwith (what ^ ": no error");
          if not (contains ~sub:expected printed) then
            failwith (Printf.sprintf "%s: wrong error: %s" what printed);
          if Atomic.get requests <> 1 then failwith (what ^ ": expected one request");
          check_entries dir []
        in
        let send_part ?status ~length sent socket =
          send_header ?status socket length;
          send socket (String.make sent 'x')
        in
        check "full disk" "Download exception: " (send_part ~length:100_000 100_000);
        (* Less than the buffer that a channel has by default. *)
        check "full disk, page of an error" "HTTP Error: 401"
          (send_part ~status:401 ~length:4096 4096);
        check "full disk, part of a file" "Download exception: "
          (send_part ~length:8192 4096))

let check_download_destination () =
  let absent = "file:///absent" in
  let refused dest_path =
    expect_failure (Printf.sprintf "Download target %s is not a regular file" dest_path)
      (fun () -> Dataset_utils.download_file absent dest_path)
  in
  with_download_dir (fun dir ->
      let dest_path = Filename.concat dir "data" in
      (* The name that version 0.1.0 used for its partial file. *)
      write_file (dest_path ^ ".part") "mine";
      Dataset_utils.download_file
        (serve [ (fun socket -> send_header socket 4; send socket "data") ]) dest_path;
      check_contents "new file" dest_path "data";
      check_contents "file with the old partial name" (dest_path ^ ".part") "mine";
      (* Another process may finish after [ensure_file] misses the file and before it calls this. *)
      Dataset_utils.download_file absent dest_path;
      check_contents "existing file" dest_path "data";
      if not Sys.win32 then (
        let copy = Filename.concat dir "copy" in
        expect_system_curl_runs "file URL" 0 (fun () ->
            Dataset_utils.download_file ("file://" ^ dest_path) copy);
        check_contents "file URL" copy "data";
        Sys.remove copy);
      check_entries dir [ "data"; "data.part" ]);
  with_download_dir (fun dir ->
      refused dir;
      check_entries dir []);
  if not Sys.win32 then
    with_download_dir (fun dir ->
        let path = Filename.concat dir in
        Unix.symlink "absent" (path "dangling");
        refused (path "dangling");
        Unix.symlink "loop" (path "loop");
        refused (path "loop");
        Unix.mkfifo (path "fifo") 0o600;
        refused (path "fifo");
        write_file (path "real") "mine";
        Unix.symlink "real" (path "link");
        Dataset_utils.download_file absent (path "link");
        if Unix.readlink (path "link") <> "real" then failwith "a symlink to a file was replaced";
        check_contents "file behind the symlink" (path "real") "mine";
        check_entries dir [ "dangling"; "fifo"; "link"; "loop"; "real" ])

(* Files that a killed process leaves. The cache is below the current directory, in the sandbox. *)

let with_cache_dir f =
  let parent = Dataset_utils.get_cache_dir "tests" in
  Dataset_utils.mkdir_p parent;
  let dir = Filename.temp_dir ~temp_dir:parent "leftovers-" "" in
  Fun.protect ~finally:(fun () -> remove_tree dir) (fun () -> f dir)

(* A call that writes to [dir], and so looks for leftovers there. *)
let download_small dir name =
  Dataset_utils.download_file
    (serve [ (fun socket -> send_header socket 5; send socket "small") ])
    (Filename.concat dir name)

(* Returns the name of the staging directory too, the only new entry. *)
let start_paused_download dir name =
  let before = sorted_entries dir in
  let download = paused 'a' in
  let pid = start_download (serve [ send_paused download ]) (Filename.concat dir name) in
  Semaphore.Binary.acquire download.half_sent;
  match List.filter (fun entry -> not (List.mem entry before)) (sorted_entries dir) with
  | [ staging ] -> (download, pid, staging)
  | _ -> failwith "expected one new temporary directory"

let check_killed_download () =
  with_cache_dir (fun dir ->
      let killed, killed_pid, _ = start_paused_download dir "killed" in
      let living, living_pid, staging = start_paused_download dir "living" in
      kill killed_pid;
      download_small dir "small";
      check_entries dir [ "small"; staging ];
      resume killed;
      resume living;
      expect_success "living beside a leftover" living_pid;
      check_contents "living beside a leftover" (Filename.concat dir "living") living.contents;
      check_entries dir [ "living"; "small" ])

let extract_argument = "--extract-and-wait"
let fork_argument = "--extract-after-killed-fork"

let extract_and_wait cache_dir checking_path =
  extract_cifar cache_dir ~check:(fun _ ->
      write_file checking_path "";
      while true do Unix.sleep 60 done;
      Ok ())

let kill_extraction pid checking_path =
  while not (Sys.file_exists checking_path) do
    (* A child that has failed never writes the file. *)
    (match Unix.waitpid [ WNOHANG ] pid with
    | 0, _ -> ()
    | _, status ->
        let status =
          match status with
          | WEXITED code -> Printf.sprintf "exit status %d" code
          | WSIGNALED signal | WSTOPPED signal -> Printf.sprintf "signal %d (OCaml number)" signal
        in
        failwith ("the extracting process ended early: " ^ status));
    Thread.delay 0.01
  done;
  kill pid;
  Sys.remove checking_path

let start_extraction ?(stderr = Unix.stderr) argument cache_dir checking_path =
  Unix.create_process Sys.executable_name
    [| Sys.executable_name; argument; cache_dir; checking_path |]
    Unix.stdin Unix.stdout stderr

(* In a process of its own, since this one has threads. *)
let extract_after_killed_fork cache_dir checking_path =
  match Unix.fork () with
  | 0 -> extract_and_wait cache_dir checking_path
  | pid ->
      kill_extraction pid checking_path;
      extract_cifar cache_dir ~check:(fun _ -> Ok ())

let check_killed_fork () =
  if not Sys.win32 then
    with_cache_dir (fun dir ->
        write_cifar_archive dir;
        expect_success "extraction after a killed fork"
          (start_extraction fork_argument dir (Filename.concat dir "checking"));
        check_entries dir [ cifar_archive_name; cifar_dir_name ])

let check_killed_extraction () =
  with_cache_dir (fun dir ->
      write_cifar_archive dir;
      let checking_path = Filename.concat dir "checking" in
      kill_extraction (start_extraction extract_argument dir checking_path) checking_path;
      if List.length (sorted_entries dir) <> 2 then
        failwith "expected the leftover of the killed process beside the archive";
      check_cifar_records (load_cifar dir);
      check_entries dir [ cifar_archive_name; cifar_dir_name ])

let check_failed_extraction () =
  with_cache_dir (fun dir ->
      (* A file in place of the directory, which the extraction refuses. *)
      write_file (Filename.concat dir cifar_dir_name) "";
      let checking_path = Filename.concat dir "checking" in
      let errors_path = Filename.concat dir "errors" in
      let start argument =
        let stderr = Unix.openfile errors_path [ O_WRONLY; O_CREAT; O_TRUNC; O_CLOEXEC ] 0o600 in
        Fun.protect ~finally:(fun () -> Unix.close stderr) (fun () ->
            start_extraction ~stderr argument dir checking_path)
      in
      (* The status of an uncaught exception. *)
      let expected = "the extracting process ended early: exit status 2" in
      expect_failure expected (fun () -> kill_extraction (start extract_argument) checking_path);
      if not Sys.win32 then (
        ignore (Unix.waitpid [] (start fork_argument));
        if not (contains ~sub:expected (read_file errors_path)) then
          failwith "the status of the forked child was not reported"))

(* Windows has a tar of its own, and Git for Windows brings GNU tar. The order of [PATH] decides
   which one runs. *)
let with_each_tar f =
  if not Sys.win32 then f ()
  else
    let path = Sys.getenv "PATH" in
    let with_tar_of dir version =
      if not (Sys.file_exists (Filename.concat dir "tar.exe")) then
        Printf.printf "SKIP extraction with %s: not in %s\n%!" version dir
      else (
        Unix.putenv "PATH" (dir ^ ";" ^ path);
        Fun.protect ~finally:(fun () -> Unix.putenv "PATH" path) (fun () ->
            let ic = Unix.open_process_in "tar.exe --version" in
            let printed = In_channel.input_all ic in
            ignore (Unix.close_process_in ic);
            if not (contains ~sub:version printed) then
              failwith (Printf.sprintf "expected %s, got %s" version printed);
            f ();
            Printf.printf "PASS extraction with %s\n%!" version))
    in
    with_tar_of (Filename.concat (Sys.getenv "SystemRoot") "System32") "bsdtar";
    with_tar_of "C:\\Program Files\\Git\\usr\\bin" "GNU tar"

(* After a backslash, GNU tar reads the first letters of these names as a tab and a line break. *)
let check_extraction_path ~absolute () =
  with_each_tar (fun () ->
      with_cifar_cache_dir (fun parent ->
          write_cifar_archive parent;
          let below = Filename.concat (Filename.concat parent "tests") "nina" in
          let dir = if absolute then Filename.concat (Sys.getcwd ()) below else below in
          Dataset_utils.mkdir_p dir;
          Sys.rename (Filename.concat parent cifar_archive_name)
            (Filename.concat dir cifar_archive_name);
          check_cifar_records (load_cifar dir);
          check_entries dir [ cifar_archive_name; cifar_dir_name ]))

(* Nothing holds a lock here, so only what the entries are can protect them. *)
let check_unknown_leftovers () =
  with_cache_dir (fun dir ->
      let staging name lock =
        let path = Filename.concat dir name in
        Unix.mkdir path 0o700;
        write_file (Filename.concat path "content") "content";
        Option.iter (write_file (Filename.concat path "lock")) lock
      in
      let this_host = "locked on " ^ Unix.gethostname () in
      (* Of version 0.1.1: a download, and an extraction. *)
      write_file (Filename.concat dir "dataprep-0a1b2c.part") "old";
      staging "dataprep-0a1b2d.part" None;
      (* Its archive has entries with the names of ours. *)
      staging "dataprep-0a1b2e.part" (Some this_host);
      staging "dataprep-01234567-89-000001.part" (Some "");
      staging "dataprep-01234567-89-000002.part" (Some (this_host ^ "-2"));
      staging "other-01234567-89-000003.part" (Some this_host);
      staging "dataprep-01234567-89-000004" (Some this_host);
      let kept = sorted_entries dir in
      staging "dataprep-01234567-89-000005.part" (Some this_host);
      download_small dir "small";
      check_entries dir ("small" :: kept);
      List.iter
        (fun name ->
          let path = Filename.concat dir name in
          if Sys.is_directory path then
            check_contents name (Filename.concat path "content") "content")
        kept)

(* The first removal fails on a file, and must leave the sign that lets the next one finish. *)
let check_failed_removal () =
  if not Sys.win32 && Unix.geteuid () <> 0 then
    with_cache_dir (fun dir ->
        let staging = "dataprep-01234567-89-000006.part" in
        let content = Filename.concat (Filename.concat dir staging) "content" in
        Dataset_utils.mkdir_p content;
        write_file (Filename.concat content "file") "content";
        write_file (Filename.concat (Filename.concat dir staging) "lock")
          ("locked on " ^ Unix.gethostname ());
        Unix.chmod content 0o500;
        Fun.protect
          ~finally:(fun () -> if Sys.file_exists content then Unix.chmod content 0o700)
          (fun () ->
            download_small dir "first";
            check_entries dir [ "first"; staging ]);
        download_small dir "second";
        check_entries dir [ "first"; "second" ])

(* On Unix, a process does not see its own locks, and would drop them by looking. *)
let check_own_downloads () =
  with_cache_dir (fun dir ->
      let download = paused 'a' in
      let url = serve [ send_paused download ] in
      let dest_path = Filename.concat dir "data" in
      let result = ref (Error Exit) in
      let run () =
        result := try Ok (Dataset_utils.download_file url dest_path) with exn -> Error exn
      in
      let thread = Thread.create run () in
      Semaphore.Binary.acquire download.half_sent;
      let before = sorted_entries dir in
      Fun.protect
        ~finally:(fun () -> resume download; Thread.join thread)
        (fun () ->
          download_small dir "small";
          let small = serve [ (fun socket -> send_header socket 5; send socket "small") ] in
          expect_success "another process" (start_download small (Filename.concat dir "other"));
          check_entries dir ("other" :: "small" :: before));
      (match !result with Ok () -> () | Error exn -> raise exn);
      check_contents "own download" dest_path download.contents;
      check_entries dir [ "data"; "other"; "small" ])

let check_leftover_outside_cache () =
  with_download_dir (fun dir ->
      let killed, pid, staging = start_paused_download dir "killed" in
      kill pid;
      resume killed;
      download_small dir "small";
      if not Sys.win32 then
        with_cache_dir (fun cache_dir ->
            let link = Filename.concat cache_dir "link" in
            Unix.symlink dir link;
            download_small link "linked";
            Sys.remove (Filename.concat dir "linked"));
      check_entries dir [ "small"; staging ])

(* A download or a decompression that never stops must not hold a CI job until its timeout. *)
let with_deadline check () =
  let finished = Atomic.make false in
  let watch () =
    Thread.delay 120.;
    if not (Atomic.get finished) then (
      prerr_endline "\nFAIL: a check did not end after 120 seconds";
      Unix._exit 1)
  in
  ignore (Thread.create watch ());
  Fun.protect ~finally:(fun () -> Atomic.set finished true) check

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
  (* The fallback would hide that the library's own downloads fail. *)
  let ((train_images, train_labels), (test_images, test_labels)) =
    expect_system_curl_runs name 0 load
  in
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

let run_tests () =
  if not Sys.win32 then Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  (* A proxy would not reach the server of the download tests. *)
  let excluded = List.filter_map Sys.getenv_opt [ "no_proxy"; "NO_PROXY" ] in
  Unix.putenv "no_proxy" (String.concat "," ("127.0.0.1" :: excluded));
  let failed = ref false in
  let run (name, check) =
    try check () with exn ->
      failed := true;
      Printf.eprintf "FAIL %s: %s\n%!" name (Printexc.to_string exn)
  in
  List.iter run
    [ "Mnist", check_mnist; "short IDX headers", check_short_idx_headers;
      "gzip publication", check_gzip_publish; "gzip destination", check_gzip_destination;
      "unreadable gzip", check_gzip_unreadable; "gzip lookup", check_gzip_lookup;
      "gzip linked cache", check_gzip_symlink;
      "gzip in progress", with_deadline (check_gzip_in_progress ~taken:false);
      "gzip target taken in progress", with_deadline (check_gzip_in_progress ~taken:true);
      "Cifar10", check_cifar10; "short CIFAR training batch", check_cifar_count "data_batch_5.bin";
      "short CIFAR test batch", check_cifar_count "test_batch.bin";
      "CIFAR batch ordering", check_cifar_batch_order;
      "interrupted CIFAR extraction", check_cifar_interrupted;
      "existing CIFAR cache", check_cifar_existing_cache; "extraction race", check_extraction_race;
      "extraction kinds", check_extraction_kinds;
      "two downloads", with_deadline check_two_finish;
      "one of two downloads killed", with_deadline check_one_killed;
      "slow but steady server", with_deadline check_steady_server;
      "stalled server", with_deadline check_stalled_server;
      "header of the system curl", with_deadline check_header_of_system_curl;
      "errors without a fallback", with_deadline check_final_errors;
      "token of a tokenizer download", with_deadline check_tokenizer_token;
      "full disk", with_deadline check_full_disk;
      "download destination", with_deadline check_download_destination;
      "extraction below a relative path", check_extraction_path ~absolute:false;
      "extraction below an absolute path", check_extraction_path ~absolute:true;
      "leftover of a killed download", with_deadline check_killed_download;
      "leftover of a killed extraction", with_deadline check_killed_extraction;
      "leftover of a killed fork", with_deadline check_killed_fork;
      "extraction that fails early", with_deadline check_failed_extraction;
      "unknown leftovers", with_deadline check_unknown_leftovers;
      "failed removal of a leftover", with_deadline check_failed_removal;
      "two downloads of this process", with_deadline check_own_downloads;
      "leftover outside the cache", with_deadline check_leftover_outside_cache;
      "Half_moons", check_half_moons;
      "Circles", check_circles; "unseeded generators", check_unseeded;
      "generators in two domains", check_two_domains; "Names", check_names ];
  if Sys.getenv_opt "RUN_INTEGRATION_TESTS" = Some "1" then
    List.iter
      (fun (name, check) ->
        run (name, fun () -> check (); Printf.printf "PASS %s\n%!" name))
      [ "Mnist.load", check_mnist_download; "Cifar10.load", check_cifar10_download ];
  if !failed then exit 1

let () =
  match Sys.argv with
  | [| _; argument; url; dest_path |] when argument = download_argument ->
      Dataset_utils.download_file url dest_path
  | [| _; argument; cache_dir; checking_path |] when argument = extract_argument ->
      extract_and_wait cache_dir checking_path
  | [| _; argument; cache_dir; checking_path |] when argument = fork_argument ->
      extract_after_killed_fork cache_dir checking_path
  | [| _; argument; url; dest_path |] when argument = header_argument ->
      Dataset_utils.download_file_with_headers ~headers:[ made_up_header ] url dest_path
  | _ -> run_tests ()
