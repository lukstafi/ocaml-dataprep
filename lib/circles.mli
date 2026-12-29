(** A synthetic dataset for counting circles in images. *)

(** Generation parameters. *)
module Config : sig
  type t = {
    image_size : int;  (** Width and height of the images, in pixels. *)
    max_radius : int;  (** Largest circle radius, inclusive. *)
    min_radius : int;  (** Smallest circle radius, inclusive. *)
    max_circles : int;  (** Each image holds between 1 and [max_circles] circles. *)
    seed : int option;
        (** If given, the call draws from a generator of its own started from this seed, so the
            result is reproducible, also when other calls run at the same time.

            Otherwise the call draws from a generator shared with {!Half_moons}, which continues
            from where the last call to finish, seeded or not, left it. The result then depends
            on the calls before it and, when other calls run at the same time, on timing:
            unseeded calls divide the shared draws among themselves, and a seeded call moves the
            shared generator when it finishes. *)
  }

  val default : t
  (** [{ image_size = 32; max_radius = 8; min_radius = 2; max_circles = 5; seed = None }]. *)
end

val generate :
  ?config:Config.t ->
  len:int ->
  unit ->
  (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Genarray.t
  * (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Genarray.t
(** [generate ?config ~len ()] is [(images, labels)] for [len] images.

    [images] has shape [[|len; image_size; image_size; 1|]] -- height, width, then a single
    channel -- holding [1.0] inside a circle and [0.0] elsewhere. [labels] has shape [[|len; 1|]]
    and holds the number of circles drawn in each image. Circles may overlap, so fewer than that
    may be distinguishable.

    @param config defaults to {!Config.default}.
    @param len the number of images. *)

val generate_single_prec :
  ?config:Config.t ->
  len:int ->
  unit ->
  (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Genarray.t
  * (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Genarray.t
(** Like {!generate}, with single precision elements. *)
