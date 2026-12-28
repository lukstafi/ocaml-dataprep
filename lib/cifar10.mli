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
    messages are printed on standard output. To recover from an incomplete extraction, delete
    the extracted [cifar-10-batches-bin] directory and retry.

    @raise Failure if the download or extraction fails, or a batch file has an incomplete record
      or has a record count other than 10000. *)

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
end
(** Test access to local CIFAR-10 binary batches. *)
