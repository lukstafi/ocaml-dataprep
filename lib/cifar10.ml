(* cifar10.ml *)
open Bigarray
open Dataset_utils

(* The binary distribution: one label byte, then 1024 red, 1024 green and 1024 blue bytes per image.
   The "python" distribution has the same archive layout but holds pickles. *)
let dataset_name = "cifar-10-bin"
let archive_dir_name = "cifar-10-batches-bin"
let url = "https://www.cs.toronto.edu/~kriz/cifar-10-binary.tar.gz"
let bytes_per_image = 3073
let train_batch_names = List.init 5 (fun i -> Printf.sprintf "data_batch_%d.bin" (i + 1))
let test_batch_name = "test_batch.bin"

let check_batches ~records_per_batch dataset_dir =
  let expected_size = records_per_batch * bytes_per_image in
  let problem name =
    match Unix.stat (Filename.concat dataset_dir name) with
    | { Unix.st_kind = Unix.S_REG; st_size; _ } when st_size = expected_size -> None
    | { Unix.st_kind = Unix.S_REG; st_size; _ } ->
        Some (Printf.sprintf "%s has %d bytes instead of %d" name st_size expected_size)
    | _ -> Some (name ^ " is not a regular file")
    | exception Unix.Unix_error (e, _, _) -> Some (name ^ ": " ^ Unix.error_message e)
  in
  match List.find_map problem (train_batch_names @ [ test_batch_name ]) with
  | None -> Ok ()
  | Some reason -> Error reason

let read_cifar_batch ?expected_count filename =
  Printf.printf "Reading batch file: %s\n%!" filename;
  let ic = open_in_bin filename in
  let s =
    try really_input_string ic (in_channel_length ic)
    with exn ->
      close_in_noerr ic;
      raise exn
  in
  close_in ic;

  let num_bytes = String.length s in
  if num_bytes mod bytes_per_image <> 0 then
    failwith (Printf.sprintf "File %s has unexpected size %d" filename num_bytes);

  let num_images = num_bytes / bytes_per_image in
  (match expected_count with
  | Some expected when num_images <> expected ->
      failwith
        (Printf.sprintf "File %s: expected %d records, found %d" filename expected num_images)
  | _ -> ());
  Printf.printf "Found %d images in %s.\n%!" num_images filename;

  let images = Genarray.create int8_unsigned c_layout [| num_images; 32; 32; 3 |] in
  let labels = Genarray.create int8_unsigned c_layout [| num_images |] in

  for i = 0 to num_images - 1 do
    let base_offset = i * bytes_per_image in
    Genarray.set labels [| i |] (Char.code s.[base_offset]);
    let r_offset = base_offset + 1 in
    let g_offset = r_offset + 1024 in
    let b_offset = g_offset + 1024 in
    for row = 0 to 31 do
      for col = 0 to 31 do
        let plane_idx = (row * 32) + col in
        Genarray.set images [| i; row; col; 0 |] (Char.code s.[r_offset + plane_idx]);
        (* Red *)
        Genarray.set images [| i; row; col; 1 |] (Char.code s.[g_offset + plane_idx]);
        (* Green *)
        Genarray.set images [| i; row; col; 2 |] (Char.code s.[b_offset + plane_idx])
        (* Blue *)
      done
    done
  done;
  (images, labels)

let load_batches ~dataset_dir ~records_per_batch =
  let train_batches_files = List.map (Filename.concat dataset_dir) train_batch_names in
  let read = read_cifar_batch ~expected_count:records_per_batch in
  let train_batches_data = List.map read train_batches_files in
  let test_images, test_labels = read (Filename.concat dataset_dir test_batch_name) in

  let total_train_images = List.length train_batches_files * records_per_batch in
  (* Create the final training Genarray *)
  let train_images = Genarray.create int8_unsigned c_layout [| total_train_images; 32; 32; 3 |] in
  let train_labels = Genarray.create int8_unsigned c_layout [| total_train_images |] in

  List.iteri
    (fun index (batch_images, batch_labels) ->
      let offset = index * records_per_batch in
      let img_slice = Genarray.sub_left train_images offset records_per_batch in
      let lbl_slice = Genarray.sub_left train_labels offset records_per_batch in
      Genarray.blit batch_images img_slice;
      Genarray.blit batch_labels lbl_slice)
    train_batches_data;

  ((train_images, train_labels), (test_images, test_labels))

let load_from ~cache_dir ~records_per_batch =
  let dataset_dir = Filename.concat cache_dir archive_dir_name in
  ensure_extracted_dir ~url
    ~archive_path:(Filename.concat cache_dir (Filename.basename url))
    ~target_dir:dataset_dir
    ~check:(check_batches ~records_per_batch);
  Printf.printf "Loading CIFAR-10 dataset...\n%!";
  let batches = load_batches ~dataset_dir ~records_per_batch in
  Printf.printf "CIFAR-10 loading complete.\n%!";
  batches

module For_tests = struct
  let read_cifar_batch filename = read_cifar_batch filename
  let load_batches = load_batches
  let load_from = load_from
end

let load () = load_from ~cache_dir:(get_cache_dir dataset_name) ~records_per_batch:10_000
