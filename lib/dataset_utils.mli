(** Downloading, caching and unpacking dataset files.

    The functions that touch the network or the file system print progress messages on standard
    output. *)

(** {1 Cache} *)

val get_cache_dir : string -> string
(** [get_cache_dir name] is the directory where the dataset [name] is cached, with a trailing
    directory separator. It is [name] under [~/.cache/ocaml-dataprep/datasets], or under
    [%USERPROFILE%\AppData\Local\ocaml-dataprep\datasets] on Windows. The directory is not created.

    @raise Failure if the home directory cannot be determined from the environment. *)

val mkdir_p : string -> unit
(** [mkdir_p path] creates the directory [path] along with any missing parents. It does nothing if
    [path] already is a directory.

    @raise Failure if a component of [path] exists and is not a directory, or cannot be created. *)

(** {2:temporary_files Temporary files}

    {!download_file}, {!ensure_extracted_dir} and {!ensure_decompressed_gz} write to a temporary
    directory of their own, [dataprep-*.part] in the directory of their target, and remove it when
    they end. A process that is killed leaves it there, and an unfinished CIFAR-10 download may have
    more than 100 MB. Below the directory of {!get_cache_dir}, the next of these calls that writes
    to the same directory removes it.

    The writer keeps the file [lock] in its temporary directory locked, and only a directory whose
    lock is free is removed, however old it is. These are never removed, and may be deleted by hand
    when no process is writing:
    - what is outside the cache, since that directory is the caller's, even if a symlink in the
      cache leads to it;
    - what version 0.1.1 or older left, known by its shorter name [dataprep-XXXXXX.part];
    - what a machine with another host name, which is in [lock], left on a shared file system; so a
      machine that changes its name does not remove what it left before;
    - what was left on a file system without locks: the writer goes on without one, and then [lock]
      is empty;
    - an entry of that name that is not a directory with a regular file [lock], such as a symlink.

    Some network file systems do not show the locks of one machine to another. There, the machines
    and containers that share a cache must have distinct host names that do not change: one of the
    same name takes the lock for free, and removes what the other is writing.

    On Windows, a file that a process still has open, such as a [curl] or [tar] command that outlives
    the killed process, stays until a later call. *)

(** {1 Downloading} *)

val download_file : string -> string -> unit
(** [download_file url dest_path] downloads [url] to [dest_path], creating its parent directories.

    Each call writes to a temporary file of its own beside [dest_path] and renames it once complete,
    so neither an interrupted nor a concurrent download leaves a partial [dest_path]. For what a
    killed process leaves, see {!section-temporary_files}.

    The [CURL_CA_BUNDLE] and [SSL_CERT_FILE] environment variables are honored when they name an
    existing certificate bundle; without one, libcurl uses the certificate store of the system on
    Windows and its own default elsewhere.

    When the attempt of libcurl fails, the first of these cases that applies decides:
    + The server, or the proxy, answered with an HTTP error, even if the page that came with it broke
      off or could not be written: the download ends with that error. Another client would only repeat
      the request and the headers in it. This includes the 5xx errors. A server that is overloaded or
      down is not helped by a second request at once; whether and when to call again is for the
      caller to decide.
    + The file could not be written: the download ends.
    + There were more than 30 redirects: the download ends.
    + Any other error of libcurl, for instance a TLS or connection error: the system [curl] command
      starts again from the beginning, without the user's [.curlrc].

    Either attempt stops when it receives less than 1000 bytes per second on average for 60 seconds.
    This is far below any usable connection and outlasts a short interruption, so a slow but steady
    server is not cut off: there is no limit on the total time. A connection that does not open is
    given up after curl's default of 5 minutes.

    An existing file is never replaced. What has the name [dest_path], when the call starts or when
    the download is complete, decides:
    - Nothing: the complete download takes the name.
    - A regular file, or a symlink to one: it is kept, and the call succeeds without a download or
      discards its own. Of two processes that download the same file, the second uses the file of the
      first. To download a file again, delete it before the call.
    - Anything else, such as a directory, a symlink that does not resolve, a FIFO or a device: it is
      refused and left as it is.

    The last look is just before the rename; a file that appears between the two may be replaced.

    @raise Failure
      if the download fails, [dest_path] is refused, or the download cannot be renamed to it. *)

val download_file_with_headers : ?headers:string list -> string -> string -> unit
(** Like {!download_file}, sending the additional HTTP [headers], for instance
    [["Authorization: Bearer ..."]]. They are not printed, not part of an error message, and not on
    the command line of the system [curl], which other users of the machine may read. *)

val ensure_file : string -> string -> unit
(** [ensure_file url dest_path] downloads [url] to [dest_path] with {!download_file} unless
    [dest_path] already exists.

    @raise Failure if the download fails. *)

(** {1 Unpacking} *)

val ensure_extracted_archive :
  url:string -> archive_path:string -> extract_dir:string -> check_file:string -> unit
(** [ensure_extracted_archive ~url ~archive_path ~extract_dir ~check_file] does nothing if
    [check_file], a path relative to [extract_dir], exists. Otherwise it downloads [url] to
    [archive_path] unless that exists, and extracts the archive into [extract_dir] with the system
    [tar] command. Only [.tar.gz] archives are supported.

    @raise Failure
      if the download or the extraction fails, the archive is of another type, or [check_file] is
      still missing afterwards.

    An extraction interrupted after it wrote [check_file] is taken as complete by later calls. For
    an archive that holds one directory, use {!ensure_extracted_dir}. *)

val ensure_extracted_dir :
  url:string ->
  archive_path:string ->
  target_dir:string ->
  check:(string -> (unit, string) result) ->
  unit
(** [ensure_extracted_dir ~url ~archive_path ~target_dir ~check] makes [target_dir] a directory that
    satisfies [check], which is given the path of a directory and returns [Error reason] if its
    contents are incomplete.

    If [target_dir] does not exist, [url] is downloaded to [archive_path] unless that exists, and the
    archive, of the kind {!ensure_extracted_archive} supports, is extracted into a temporary sibling
    of [target_dir]. The directory in it that has the base name of [target_dir] is renamed to
    [target_dir] once [check] accepts it. For what a killed process leaves, see
    {!section-temporary_files}.

    What already has the name [target_dir] is never changed or deleted. A directory, or a symlink to
    one, is reused if [check] accepts it. Anything else is refused. The same holds for what another
    process creates there during the extraction, which is looked for just before the rename; only an
    empty directory or, on Windows, a file that appears between the two may be replaced. The archived
    directory must hold no links to the outside of it, since they may break when it moves.

    @raise Failure
      if the download or the extraction fails, the archive is of another type, or [check] rejects an
      existing [target_dir] or the contents of the archive; the message names what to delete. *)

val ensure_decompressed_gz : gz_path:string -> target_path:string -> bool
(** [ensure_decompressed_gz ~gz_path ~target_path] decompresses the gzip file [gz_path] to
    a temporary sibling of [target_path] and renames it after successful decompression.
    An existing regular [target_path] or symlink to a regular file is reused. So is one that another
    process creates during the decompression: it is looked for just before the rename, and again if
    the rename fails. A file that appears between the look and the rename may be replaced. For what
    a killed process leaves, see {!section-temporary_files}.

    @return [false] if neither file exists, [true] otherwise.
    @raise Failure if [gz_path] cannot be read or is not valid gzip data, if the decompressed file
      cannot be written or renamed to [target_path], or if [target_path] is a dangling symlink or
      resolves to a non-regular file. *)

(** {1 Parsing} *)

val parse_float_cell : context:(unit -> string) -> string -> float
(** [parse_float_cell ~context s] is [float_of_string s].

    @param context called on failure only, to describe where [s] came from.
    @raise Failure if [s] is not a float, with a message that includes [context ()]. *)

val parse_int_cell : context:(unit -> string) -> string -> int
(** [parse_int_cell ~context s] is [int_of_string s].

    @param context called on failure only, to describe where [s] came from.
    @raise Failure if [s] is not an integer, with a message that includes [context ()]. *)

module For_tests : sig
  val download_file : stall_seconds:int -> string -> string -> unit
  (** {!Dataset_utils.download_file} with another time to wait for a stalled transfer. *)

  val system_curl_runs : unit -> int
  (** How many downloads of this process went on to the system [curl], whether it succeeded or not. *)
end
