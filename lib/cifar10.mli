(** CIFAR-10: 32x32 color images in ten classes. *)

val load :
  unit ->
  ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
  * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t)
  * ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
    * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t)
(** [load ()] is [((train_images, train_labels), (test_images, test_labels))].

    Images have shape [[|n; 32; 32; 3|]] -- height, width, then the red, green and blue channels --
    with intensities in [0..255], and labels have shape [[|n|]] with classes in [0..9]; [n] is 50000
    for the training set and 10000 for the test set.

    The binary distribution of the dataset is downloaded and extracted on first use into
    [Dataset_utils.get_cache_dir "cifar-10-bin"]; later calls read the cached copy. Progress
    messages are printed on standard output.

    The extracted directory [cifar-10-batches-bin] gets its name only when it holds six batches of
    10000 records, so an interrupted extraction does not stop the next call: see
    {!Dataset_utils.ensure_extracted_dir}. A directory of that name with a missing batch or one of
    another size, such as version 0.1.0 could leave, is refused and not changed.

    @raise Failure if the download or extraction fails, or the archive or the cached directory is
      incomplete; the message then names what to delete before the next call. *)

module For_tests : sig
  val read_cifar_batch :
    string ->
    (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
    * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t

  val load_batches :
    dataset_dir:string ->
    records_per_batch:int ->
    ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
    * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t)
    * ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
      * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t)
  (** Load the five training batches and test batch from a synthetic cache. *)

  val load_from :
    cache_dir:string ->
    records_per_batch:int ->
    ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
    * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t)
    * ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
      * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t)
  (** {!load} for another cache directory and batch size. An archive already in [cache_dir] is not
      downloaded. *)
end
(** Test access to local CIFAR-10 binary batches. *)
