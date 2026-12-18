0.12.0.0
========

- Renamed Harpie as `numhask-array`, reuniting the cleaved array substrate at a
  new major version.
- Superseded the 0.11 API with Harpie's fixed, generic, storable and unboxed
  array modules.

0.3.1.0
=======

- Added `NumHask.Array.Fixed.Field` with dense Cholesky, inversion, LU and Householder
  operations, together with the `MatField` multiplicative wrapper.

0.3.0.0
=======

- Refactored array internals around `Data.Vector.Generic`.
- Added `NumHask.Array.Generic`, `NumHask.Array.Storable`, and
  `NumHask.Array.Unboxed`.
- Added `NumHask.Array.Fixed.Generic`, `NumHask.Array.Fixed.Storable`, and
  `NumHask.Array.Fixed.Unboxed`.
- `NumHask.Array` and `NumHask.Array.Fixed` remain as boxed-vector facades.
- Added `fmapA`, `sumA`, `traverseA` to `NumHask.Array.Fixed.Generic` for
  vector-family-generic operations without a `Functor` constraint.
- Updated `NumHask.Array.Hmatrix` to bridge both dynamic and fixed storable
  rank-2 arrays.

0.2.0.0
=======

- Vectorised `NumHask.Array.Shape` value-level API: canonical functions now use
  `Data.Vector.Unboxed (VU.Vector Int)` instead of `[Int]`.
- Added `L`-suffixed list versions of all paired Shape value-level functions
  for backward compatibility.
- Updated `NumHask.Array` internal representation to store shape and strides as
  unboxed vectors; public list-based API preserved.
- Added `indexV` and `tabulateV` for zero-allocation vector-index element access
  and tabulation.
- Rewrote `prod` inner loop to use the vector-native path, restoring
  `mult` performance to the pre-vectorisation baseline.
- Added `NumHask.Array.Hmatrix` bridge module for BLAS fast path on rank-2 arrays.

0.2
===

- removed SomeArray and Arbitrary instances
- removed QuickCheck and quickcheck-instances dependencies

0.1
===

- cleaved from numhask-array-0.11

0.11.1
===

* bump numhask-0.12

0.11.0.0
===

* new operators: indices, sequent, takes, undiag
* Divisive instance for Array
* inverse machinery: chol, invtri

0.9.2
==
* fixes for numhask-0.9

0.9.1
===
* GHC 9.0.1 support
* API fixes

0.8.0
=====

* GHC 8.10.2 support
* Removed hmatrix support. See [numhask-hmatrix](https://github.com/tonyday567/numhask-hmatrix)

0.7.0
=====

* GHC 8.10.1 support

