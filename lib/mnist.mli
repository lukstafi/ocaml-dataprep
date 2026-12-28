(** MNIST and Fashion-MNIST: 28x28 grayscale images in ten classes. *)

val load :
  fashion_mnist:bool ->
  ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
  * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t)
  * ((int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
    * (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t)
(** [load ~fashion_mnist] is [((train_images, train_labels), (test_images, test_labels))] for MNIST,
    or for Fashion-MNIST when [fashion_mnist] is [true].

    Images have shape [[|n; 28; 28|]] with pixel intensities in [0..255], and labels have shape
    [[|n|]] with classes in [0..9]; [n] is 60000 for the training set and 10000 for the test set.

    The four files are downloaded and decompressed on first use into
    [Dataset_utils.get_cache_dir "mnist/"] (["fashion-mnist/"] for Fashion-MNIST); later calls read
    the cached copies. If a cached IDX file is truncated, delete the file named in the error and
    retry. Progress messages are printed on standard output.

    @raise Failure if a download fails or a file is not a well-formed IDX file. *)

module For_tests : sig
  val read_images :
    string -> (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t

  val read_labels :
    string -> (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
end
(** Test access to the MNIST parsers for uncompressed local IDX files. *)
