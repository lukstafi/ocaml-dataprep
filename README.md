# ocaml-dataprep

A minimalistic OCaml library providing dataset loaders and utilities for machine learning projects.

## Features

- **Dataset loaders**: MNIST, Fashion-MNIST, CIFAR-10
- **Synthetic data generators**: Half moons, Circles (for classification tasks)
- **Tokenizer utilities**: Character-level bigram tokenization for names

## Installation

```bash
opam pin add dataprep https://github.com/ahrefs/ocaml-dataprep.git
```

## Usage

```ocaml
(* Load MNIST dataset *)
let (train_images, train_labels), (test_images, test_labels) =
  Dataprep.Mnist.load ~fashion_mnist:false

(* Generate half-moons synthetic data *)
let coordinates, labels =
  Dataprep.Half_moons.generate ~len:100 ()

(* Load CIFAR-10 dataset *)
let (train_images, train_labels), (test_images, test_labels) =
  Dataprep.Cifar10.load ()
```

## Modules

- `Dataset_utils` - Utilities for downloading and caching datasets
- `Mnist` - MNIST and Fashion-MNIST dataset loaders
- `Cifar10` - CIFAR-10 dataset loader
- `Half_moons` - Half moons synthetic dataset generator
- `Circles` - Circle counting synthetic dataset generator
- `Names` - Character-level bigram tokenization utilities
- `Rand` - Reproducible random number generator for tests

## Data Files

The `names.txt` file (list of names for bigram tokenization) is installed to the dune-site `data` location.

## Attribution

Originally vendored from [Raven/nx-datasets](https://github.com/raven-ml/raven/tree/main/nx-datasets) as of version 0.1.0, without the `nx` adapter. Updated with platform-specific cache locations and Windows compatibility.

## License

BSD-2-Clause
