(* dataset_utils.ml *)

let () = Curl.global_init Curl.CURLINIT_GLOBALALL

let mkdir_p path perm =
  if path = "" || path = "." || path = Filename.dir_sep then ()
  else
    (* Handle Windows drive letters specially *)
    let path_to_split, _is_absolute, initial_prefix =
      if (Sys.win32 || Sys.cygwin) && String.length path >= 2 && path.[1] = ':' then
        (* Windows path with drive letter like C:\path or C:/path *)
        let drive_prefix = String.sub path 0 2 ^ Filename.dir_sep in
        let rest =
          if String.length path > 3 then String.sub path 3 (String.length path - 3) else ""
        in
        (rest, true, drive_prefix)
      else if path <> "" && path.[0] = Filename.dir_sep.[0] then
        (* Absolute path starting with separator *)
        let rest =
          if String.length path > 1 then String.sub path 1 (String.length path - 1) else ""
        in
        (rest, true, Filename.dir_sep)
      else
        (* Relative path *)
        (path, false, ".")
    in
    let components =
      String.split_on_char Filename.dir_sep.[0] path_to_split |> List.filter (( <> ) "")
    in

    ignore
      (List.fold_left
         (fun current_prefix comp ->
           let next_path =
             if current_prefix = Filename.dir_sep then Filename.dir_sep ^ comp
             else Filename.concat current_prefix comp
           in
           (if Sys.file_exists next_path then (
              if not (Sys.is_directory next_path) then
                failwith (Printf.sprintf "mkdir_p: '%s' exists but is not a directory" next_path))
            else
              try Unix.mkdir next_path perm with
              | Unix.Unix_error (Unix.EEXIST, _, _) ->
                  if not (Sys.is_directory next_path) then
                    failwith
                      (Printf.sprintf "mkdir_p: '%s' appeared as non-directory file after EEXIST"
                         next_path)
              | Unix.Unix_error (e, fn, arg) ->
                  failwith
                    (Printf.sprintf "mkdir_p: Cannot create directory '%s': %s (%s %s)" next_path
                       (Unix.error_message e) fn arg)
              | ex ->
                  failwith
                    (Printf.sprintf "mkdir_p: Unexpected error creating directory '%s': %s"
                       next_path (Printexc.to_string ex)));
           next_path)
         initial_prefix components);
    ()

module Xdg = struct
  let home =
    if Sys.win32 || Sys.cygwin then
      try Sys.getenv "USERPROFILE"
      with Not_found -> (
        try Sys.getenv "HOMEPATH"
        with Not_found ->
          failwith "Neither USERPROFILE nor HOMEPATH environment variables are set.")
    else try Sys.getenv "HOME" with Not_found -> failwith "HOME environment variable not set."

  let cache_base =
    let sep = Filename.dir_sep in
    if Sys.win32 || Sys.cygwin then
      home ^ sep ^ "AppData" ^ sep ^ "Local" ^ sep ^ "ocaml-dataprep" ^ sep ^ "datasets" ^ sep
    else home ^ sep ^ ".cache" ^ sep ^ "ocaml-dataprep" ^ sep ^ "datasets" ^ sep
end

let get_cache_dir dataset_name = Xdg.cache_base ^ dataset_name ^ Filename.dir_sep
let mkdir_p dir = try mkdir_p dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()

(* The libcurl the bindings link may ship without a default CA bundle; honor the conventional
   environment overrides when they point at an existing bundle. The libcurl that opam installs on
   Windows is one: it uses OpenSSL, configured with [--without-ca-bundle], and trusts no certificate
   until it is told to read the store of the system. That store would add to a bundle, so it is left
   out when the user names one. *)
let configure_ca h =
  let from_env name =
    match Sys.getenv_opt name with
    | Some p when p <> "" && Sys.file_exists p -> Some p
    | _ -> None
  in
  match (from_env "CURL_CA_BUNDLE", from_env "SSL_CERT_FILE") with
  | Some p, _ | None, Some p -> h#set_cainfo p
  | None, None -> if Sys.win32 then h#set_ssl_options [ Curl.CURLSSLOPT_NATIVE_CA ]

(* [lstat] first, so that a symlink that does not resolve is refused instead of being replaced. *)
let regular_file_exists ~role path =
  let links_to_regular () =
    try (Unix.stat path).Unix.st_kind = Unix.S_REG with Unix.Unix_error _ -> false
  in
  match (Unix.lstat path).Unix.st_kind with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false
  | exception Unix.Unix_error (e, _, _) ->
      failwith (Printf.sprintf "%s %s cannot be looked up: %s" role path (Unix.error_message e))
  | Unix.S_REG -> true
  | Unix.S_LNK when links_to_regular () -> true
  | _ -> failwith (Printf.sprintf "%s %s is not a regular file" role path)

(* Links are removed, never followed. Another process may be removing the same tree, so each entry
   may be missing; when this returns, [path] is gone. *)
let rec remove_tree path =
  try
    match (Unix.lstat path).Unix.st_kind with
    | Unix.S_DIR ->
        Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
        Unix.rmdir path
    | _ -> Unix.unlink path
  with Unix.Unix_error (Unix.ENOENT, _, _) -> ()

(* Each writer has a staging directory of its own, [dataprep-*.part], beside its target. In it are
   [content], the file or directory that is renamed to the target, and [lock], a file that the
   writer keeps locked. The system releases the lock when the process ends, however it ends, so a
   lock that can be taken shows that no writer is left. [lock] is not a file that is renamed or that
   a child process writes, because closing any descriptor of a locked file releases the lock on
   Unix, and because on Windows the lock would keep the system curl out. *)
let content_path staging_dir = Filename.concat staging_dir "content"
let lock_path staging_dir = Filename.concat staging_dir "lock"
let staging_prefix = "dataprep-"
let staging_suffix = ".part"

(* On Unix, a process can always take its own locks, and loses them when it closes the file. So it
   must know its own directories, those of its other threads and domains, by their name. The random
   number is for process ids that repeat, as in containers. A forked child has the same number, but
   not the locks. *)
let own_staging_prefix =
  let random = Random.State.bits (Random.State.make_self_init ()) in
  fun () -> Printf.sprintf "%s%08x-%d-" staging_prefix random (Unix.getpid ())

(* Written once the lock is held: without it, a free lock tells nothing, since the writer may not
   have come to it or its file system may have no locks. It names the machine because on
   some network file systems the locks of other machines do not show; there, machines of the same
   name are not told apart. *)
let lock_mark () = "locked on " ^ Unix.gethostname ()

(* The lock lasts until the descriptor is closed. A writer that gets no lock works without one, and
   what it leaves is never removed. *)
let lock_staging_dir staging_dir =
  match
    Unix.openfile (lock_path staging_dir) [ O_RDWR; O_CREAT; O_EXCL; O_CLOEXEC ] 0o600
  with
  | exception Unix.Unix_error _ -> None
  | fd ->
      (try
         Unix.lockf fd F_TLOCK 1;
         let mark = lock_mark () in
         ignore (Unix.write_substring fd mark 0 (String.length mark))
       with Unix.Unix_error _ -> ());
      Some fd

let is_abandoned staging_dir =
  let lock = lock_path staging_dir in
  (* An empty file is not even locked here, since its writer may be about to lock it. *)
  let is_marked { Unix.st_kind; st_size; _ } = st_kind = S_REG && st_size > 0 in
  try
    (Unix.lstat staging_dir).st_kind = S_DIR
    && is_marked (Unix.lstat lock)
    &&
    let fd = Unix.openfile lock [ O_RDWR; O_CLOEXEC ] 0 in
    Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
        Unix.lockf fd F_TLOCK 1;
        let buffer = Bytes.create 1024 in
        let length = Unix.read fd buffer 0 (Bytes.length buffer) in
        Bytes.sub_string buffer 0 length = lock_mark ())
  with Unix.Unix_error _ -> false

(* The lock file goes only once the content is gone, so that what an interrupted or failed removal
   leaves is still known as abandoned. *)
let remove_staging_dir staging_dir =
  try
    remove_tree (content_path staging_dir);
    remove_tree (lock_path staging_dir);
    Unix.rmdir staging_dir
  with Unix.Unix_error _ | Sys_error _ -> ()

(* Another directory is the caller's, also when a symlink or [..] leads to it from the cache. *)
let is_in_cache dir =
  let resolve dir = Filename.concat (Unix.realpath dir) "" in
  try String.starts_with ~prefix:(resolve Xdg.cache_base) (resolve dir)
  with Unix.Unix_error _ -> false

(* Names of [own_staging_prefix], of any process. Version 0.1.1 has [dataprep-XXXXXX.part], where an
   extracted archive may have entries with the names of ours. *)
let is_staging_name name =
  match String.split_on_char '-' name with
  | [ _; _random; _pid; _ ] ->
      String.starts_with ~prefix:staging_prefix name
      && String.ends_with ~suffix:staging_suffix name
  | _ -> false

let remove_abandoned dir =
  if is_in_cache dir then
    let own_prefix = own_staging_prefix () in
    let names = try Sys.readdir dir with Sys_error _ -> [||] in
    Array.iter
      (fun name ->
        let staging_dir = Filename.concat dir name in
        if is_staging_name name
           && (not (String.starts_with ~prefix:own_prefix name))
           && is_abandoned staging_dir
        then remove_staging_dir staging_dir)
      names

(* Calls [f content_path], where nothing exists yet, for a target in [parent]. Concurrent calls
   cannot publish each other's partial output, and a killed process leaves nothing that a later call
   takes for complete. *)
let with_staging_dir parent f =
  remove_abandoned parent;
  let staging_dir = Filename.temp_dir ~temp_dir:parent (own_staging_prefix ()) staging_suffix in
  let lock = lock_staging_dir staging_dir in
  Fun.protect
    ~finally:(fun () ->
      (* First, since Windows does not remove an open file. *)
      Option.iter Unix.close lock;
      remove_staging_dir staging_dir)
    (fun () -> f (content_path staging_dir))

(* Calls [f ~publish part_path oc] on a new temporary file, which [publish] renames to [path]. [oc]
   must be closed before [publish], for Windows. *)
let with_part_file path f =
  with_staging_dir (Filename.dirname path) (fun part_path ->
      let oc =
        open_out_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o666 part_path
      in
      Fun.protect
        ~finally:(fun () -> close_out_noerr oc)
        (fun () -> f ~publish:(fun () -> Sys.rename part_path path) part_path oc))

(* Calls [publish] of {!with_part_file} unless the target exists, and returns whether it did. On
   Windows, the rename fails when another process has just published the file and has it open. *)
let publish_unless_exists ~target_exists publish =
  (not (target_exists ()))
  &&
  match publish () with
  | () -> true
  | exception Sys_error _ when target_exists () -> false

let report_kept path = Printf.printf "%s already exists; keeping it.\n%!" path

(* A transfer slower than this on average for [stall_seconds] has stalled. There is no limit on the
   total time: it would be a minimal speed that grows with the size of the file. *)
let stall_bytes_per_second = 1000
let default_stall_seconds = 60

(* Runs [exe] with [input] as its standard input. This process keeps the read end of the pipe open
   until everything is written, so that an [exe] that ends early causes no SIGPIPE here. The price:
   an [exe] that ends without reading an [input] larger than the buffer of the pipe (at least 4 KB)
   is waited for without end. Do not use it for one that may refuse its arguments first. *)
let run_with_input exe args input =
  let input_read, input_write = Unix.pipe ~cloexec:true () in
  let oc = Unix.out_channel_of_descr input_write in
  let pid =
    Fun.protect
      ~finally:(fun () ->
        close_out_noerr oc;
        Unix.close input_read)
      (fun () ->
        let pid =
          Unix.create_process exe (Array.of_list (exe :: args)) input_read Unix.stdout Unix.stderr
        in
        output_string oc input;
        close_out oc;
        pid)
  in
  let rec wait () =
    try snd (Unix.waitpid [] pid) with Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
  in
  wait ()

(* The text of a curl configuration file that sets [headers]. Between double quotes, curl reads a
   backslash as the start of an escape sequence, and a line break would start another option. *)
let curl_header_config headers =
  let quote header =
    let buffer = Buffer.create (String.length header) in
    String.iter
      (function
        | ('"' | '\\') as c ->
            Buffer.add_char buffer '\\';
            Buffer.add_char buffer c
        | '\n' -> Buffer.add_string buffer "\\n"
        | '\r' -> Buffer.add_string buffer "\\r"
        | c -> Buffer.add_char buffer c)
      header;
    Buffer.contents buffer
  in
  String.concat "" (List.map (fun hdr -> Printf.sprintf "header = \"%s\"\n" (quote hdr)) headers)

let system_curl_runs = Atomic.make 0

(* The command-line curl uses the OS certificate store (Schannel on Windows, the system OpenSSL
   configuration elsewhere), so it succeeds where a CA-bundle-less libcurl fails; used as a
   fallback when libcurl fails. [-f] makes HTTP errors fail the command instead of saving the error
   page. *)
let system_curl_download ~stall_seconds ~headers url part_path =
  let curl_exe =
    if Sys.win32 then
      let sys32 = "C:\\Windows\\System32\\curl.exe" in
      if Sys.file_exists sys32 then sys32 else "curl"
    else "curl"
  in
  (* Schannel hard-fails when certificate revocation servers are unreachable
     (CRYPT_E_REVOCATION_OFFLINE); best-effort keeps the chain validation while tolerating an
     offline revocation check, like browsers do. Windows-only flag. *)
  let revoke_args = if Sys.win32 then [ "--ssl-revoke-best-effort" ] else [] in
  let stall_args =
    [ "--speed-limit"; string_of_int stall_bytes_per_second;
      "--speed-time"; string_of_int stall_seconds ]
  in
  (* [-q], which must come first, keeps out the configuration file of the user: it could limit the
     total time, or have the output written to another file. *)
  (* The headers go through the standard input, since other users of the machine may read the
     command line, and a header may hold a token. A file could outlive a killed process. curl reads
     them before it looks at the arguments that follow. *)
  let args =
    [ "-q"; "--config"; "-"; "-fL" ] @ stall_args @ [ "-o"; part_path ] @ revoke_args @ [ url ]
  in
  Atomic.incr system_curl_runs;
  match run_with_input curl_exe args (curl_header_config headers) with
  | Unix.WEXITED 0 -> Ok ()
  | _ -> Error "system curl fallback failed"
  | exception exn ->
      Error (Printf.sprintf "system curl fallback: %s" (Printexc.to_string exn))

(* Whether another client may succeed where the attempt with libcurl failed. *)
type attempt_error =
  | Libcurl_failed of string
  | Final of string  (* The server has answered, or the file cannot be written. *)

let download_impl ?(stall_seconds = default_stall_seconds) ~headers url dest_path =
  let dest_dir = Filename.dirname dest_path in
  mkdir_p dest_dir;
  Printf.printf "Attempting to download %s to %s\n%!" (Filename.basename url) dest_path;
  let target_exists () = regular_file_exists ~role:"Download target" dest_path in
  let bindings_attempt oc =
    let h = new Curl.handle in
    h#set_url url;
    (* Follow redirects *)
    h#set_followlocation true;
    (* The default since libcurl 8.3; there was no limit before. *)
    h#set_maxredirs 30;
    h#set_lowspeedlimit stall_bytes_per_second;
    h#set_lowspeedtime stall_seconds;
    (* No version: nothing here would keep it in step with the package. *)
    h#set_useragent "ocaml-dataprep";
    configure_ca h;
    if headers <> [] then h#set_httpheader headers;
    let final_exn exn =
      Error (Final (Printf.sprintf "Download exception: %s" (Printexc.to_string exn)))
    in
    (* The bindings discard an exception of the callback, and the errors of libcurl do not tell it
       from others in every case. Without a buffer, each write happens in the callback. *)
    let write_error = ref None in
    Out_channel.set_buffered oc false;
    let result =
      try
        h#set_writefunction (fun s ->
            (try output_string oc s
             with exn ->
               write_error := Some exn;
               raise exn);
            String.length s);
        let transfer =
          match h#perform with
          | () -> Ok ()
          | exception Curl.CurlException (code, _, msg) -> Error (code, msg)
        in
        let status = h#get_responsecode and proxy_status = h#get_httpconnectcode in
        let http_error =
          match transfer with
          (* A [file:] URL has no response code. *)
          | Ok () when status = 0 || (status >= 200 && status < 300) -> None
          | Ok () -> Some (string_of_int status)
          (* The page that came with the error broke off; the answer stands. *)
          | Error _ when status >= 400 -> Some (string_of_int status)
          | Error _ when proxy_status >= 400 ->
              Some (Printf.sprintf "%d from the proxy" proxy_status)
          | Error _ -> None
        in
        (* The order is part of the interface. *)
        match (http_error, !write_error, transfer) with
        | Some status, _, _ -> Error (Final ("HTTP Error: " ^ status))
        | None, Some exn, _ -> final_exn exn
        (* Not a pattern: [code] is outside of its type for the errors that the bindings do not
           know. *)
        | None, None, Error (code, msg) when code = Curl.CURLE_TOO_MANY_REDIRECTS ->
            Error (Final ("Curl error: " ^ msg))
        | None, None, Error (_, msg) -> Error (Libcurl_failed ("Curl error: " ^ msg))
        | None, None, Ok () ->
            close_out oc;
            Ok ()
      with exn -> final_exn exn
    in
    (* Closed before the system curl writes to the file, and before the rename on Windows. *)
    close_out_noerr oc;
    h#cleanup;
    result
  in
  (* Looked for here too: another process may have finished since the caller missed the file. *)
  if target_exists () then report_kept dest_path
  else
    with_part_file dest_path (fun ~publish part_path oc ->
        let result =
          match bindings_attempt oc with
          | Ok () -> Ok ()
          | Error (Final msg) -> Error msg
          | Error (Libcurl_failed msg) -> (
              Printf.printf "Bindings download failed (%s); retrying with the system curl.\n%!" msg;
              match system_curl_download ~stall_seconds ~headers url part_path with
              | Ok () -> Ok ()
              | Error msg2 -> Error (msg ^ "; " ^ msg2))
        in
        (match result with
        | Ok () -> ()
        | Error msg -> failwith (Printf.sprintf "Failed to download %s: %s" url msg));
        match publish_unless_exists ~target_exists publish with
        | true -> Printf.printf "Downloaded %s successfully.\n%!" (Filename.basename dest_path)
        | false -> report_kept dest_path
        | exception Sys_error msg ->
            failwith (Printf.sprintf "Cannot move the download to %s: %s" dest_path msg))

let download_file url dest_path = download_impl ~headers:[] url dest_path
let download_file_with_headers ?(headers = []) url dest_path = download_impl ~headers url dest_path

let ensure_file url dest_path =
  if not (Sys.file_exists dest_path) then download_file url dest_path
  else Printf.printf "Found file %s.\n%!" dest_path

let extract_archive ~archive_path ~extract_dir =
  Printf.printf "Extracting %s to %s ...\n%!" archive_path extract_dir;
  (* Basic support for tar.gz *)
  if Filename.check_suffix archive_path ".tar.gz" then
    (* Try different extraction methods based on platform *)
    let extract_success =
      if Sys.win32 || Sys.cygwin then (
        (* On Windows, try to use tar.exe if available (Windows 10+), otherwise fail gracefully *)
        (* It may be the tar of Windows or GNU tar. GNU tar reads a backslash in the argument of [-C]
           as the start of an escape sequence, and what precedes a colon in the name of the archive
           as a host name. Neither option to turn this off is known to the tar of Windows. *)
        let slashed_dir = String.map (function '\\' -> '/' | c -> c) extract_dir in
        let command =
          Printf.sprintf "tar.exe -xzf - -C %s < %s" (Filename.quote slashed_dir)
            (Filename.quote archive_path)
        in
        Printf.printf "Executing: %s\n%!" command;
        try
          let exit_code = Unix.system command in
          if exit_code = Unix.WEXITED 0 then (
            Printf.printf "Extracted archive successfully using tar.exe.\n%!";
            true)
          else (
            Printf.printf "tar.exe failed.\n%!";
            false)
        with _ ->
          Printf.printf "tar.exe not available on this Windows system.\n%!";
          false)
      else
        (* On Unix-like systems, use standard tar command *)
        let command =
          Printf.sprintf "tar xzf %s -C %s" (Filename.quote archive_path)
            (Filename.quote extract_dir)
        in
        Printf.printf "Executing: %s\n%!" command;
        let exit_code = Unix.system command in
        exit_code = Unix.WEXITED 0
    in
    if not extract_success then
      failwith
        (Printf.sprintf
           "Archive extraction failed for %s. If the archive is damaged, delete it and retry. On \
            Windows, ensure tar.exe is available (Windows 10+) or extract manually."
           archive_path)
    else Printf.printf "Archive extracted successfully.\n%!"
  else failwith (Printf.sprintf "Unsupported archive type for %s (only .tar.gz)" archive_path)

let ensure_extracted_archive ~url ~archive_path ~extract_dir ~check_file =
  let check_file_full_path = Filename.concat extract_dir check_file in
  if not (Sys.file_exists check_file_full_path) then (
    Printf.printf "Extracted file %s not found.\n%!" check_file_full_path;
    ensure_file url archive_path;

    mkdir_p extract_dir;
    extract_archive ~archive_path ~extract_dir;

    if not (Sys.file_exists check_file_full_path) then
      failwith
        (Printf.sprintf "Extraction failed, %s not found after extraction." check_file_full_path))
  else Printf.printf "Found extracted file %s.\n%!" check_file_full_path

let ensure_extracted_dir ~url ~archive_path ~target_dir ~check =
  let target_exists () =
    (* [lstat], so that a dangling symlink is refused before the download. *)
    match Unix.lstat target_dir with
    | _ -> true
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false
  in
  (* [check] judges the contents only, and may accept a file. *)
  let check_dir stat dir =
    match (stat dir).Unix.st_kind with
    | Unix.S_DIR -> check dir
    | _ -> Error "it is not a directory"
    | exception Unix.Unix_error (e, _, _) -> Error (Unix.error_message e)
  in
  if target_exists () then
    match check_dir Unix.stat target_dir with
    | Ok () -> Printf.printf "Found extracted directory %s.\n%!" target_dir
    | Error reason ->
        failwith
          (Printf.sprintf "The cached %s is incomplete: %s. Delete it and retry." target_dir reason)
  else (
    Printf.printf "Extracted directory %s not found.\n%!" target_dir;
    ensure_file url archive_path;
    let parent = Filename.dirname target_dir in
    mkdir_p parent;
    with_staging_dir parent (fun content_dir ->
        Sys.mkdir content_dir 0o700;
        extract_archive ~archive_path ~extract_dir:content_dir;
        let staged_dir = Filename.concat content_dir (Filename.basename target_dir) in
        (match check_dir Unix.lstat staged_dir with
        | Ok () -> ()
        | Error reason ->
            failwith
              (Printf.sprintf "The archive %s is incomplete: %s. Delete it and retry." archive_path
                 reason));
        (* Another process may have taken the name. A directory that has files is safe even from the
           rename, on any platform; the look before it protects the rest. *)
        try
          if target_exists () then raise (Sys_error "the name is taken");
          Sys.rename staged_dir target_dir
        with Sys_error msg -> (
          match check_dir Unix.stat target_dir with
          | Ok () -> Printf.printf "Another process extracted %s.\n%!" target_dir
          | Error reason ->
              failwith
                (Printf.sprintf "Cannot move the extracted files to %s: %s (%s)" target_dir msg
                   reason))))

let ensure_decompressed_gz ~gz_path ~target_path =
  let target_exists () = regular_file_exists ~role:"Decompression target" target_path in
  let fail reason =
    failwith (Printf.sprintf "Cannot decompress %s to %s: %s" gz_path target_path reason)
  in
  (* [Sys.file_exists] would also call a file missing that it cannot look up. *)
  let gz_exists () =
    match Unix.stat gz_path with
    | _ -> true
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false
    | exception Unix.Unix_error (e, _, _) -> fail (Unix.error_message e)
  in
  if target_exists () then (
    Printf.printf "Found decompressed file %s.\n%!" target_path;
    true)
  else if gz_exists () then (
    Printf.printf "Decompressing %s ...\n%!" gz_path;
    match
      with_part_file target_path (fun ~publish _ oc ->
          let ic = Gzip.open_in gz_path in
          Fun.protect ~finally:(fun () -> Gzip.close_in ic) (fun () ->
              let buf = Bytes.create 4096 in
              let rec loop () =
                let n = Gzip.input ic buf 0 (Bytes.length buf) in
                if n > 0 then (
                  output oc buf 0 n;
                  loop ())
              in
              loop ());
          close_out oc;
          publish_unless_exists ~target_exists publish)
    with
    | published ->
        if published then Printf.printf "Decompressed to %s.\n%!" target_path
        else report_kept target_path;
        true
    | exception Gzip.Error msg -> failwith (Printf.sprintf "Gzip error for %s: %s" gz_path msg)
    | exception Sys_error msg -> fail msg)
  else (
    Printf.printf "Compressed file %s not found.\n%!" gz_path;
    false)

let parse_float_cell ~context s =
  try float_of_string s
  with Failure _ | Invalid_argument _ ->
    failwith (Printf.sprintf "Failed to parse float '%s' (%s)" s (context ()))

let parse_int_cell ~context s =
  try int_of_string s
  with Failure _ | Invalid_argument _ ->
    failwith (Printf.sprintf "Failed to parse int '%s' (%s)" s (context ()))

module For_tests = struct
  let download_file ~stall_seconds url dest_path =
    download_impl ~stall_seconds ~headers:[] url dest_path

  let system_curl_runs () = Atomic.get system_curl_runs
end
