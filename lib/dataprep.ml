(** Dataset loaders, synthetic data generators and tokenizers for machine learning.

    This module is the interface of the library: the modules it does not list, such as the random
    number generator behind the synthetic datasets, are internal. *)

(** {1 Datasets} *)

module Mnist = Mnist
module Cifar10 = Cifar10
module Names = Names

(** {1 Synthetic data} *)

module Half_moons = Half_moons
module Circles = Circles

(** {1 Tokenizers} *)

module Bpe = Bpe

(** {1 Utilities} *)

module Dataset_utils = Dataset_utils
