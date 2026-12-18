numhask-array
===

[![Hackage](https://img.shields.io/hackage/v/numhask-array.svg)](https://hackage.haskell.org/package/numhask-array)
[![Build Status](https://github.com/tonyday567/numhask-array/workflows/build/badge.svg)](https://github.com/tonyday567/numhask-array/actions) <img src="https://static.wikia.nocookie.net/monster/images/2/28/Harpy.jpg" alt="numhask-array" width="100"/>

Haskell array programming, interface and environment (numhask-array).

**numhask-array** is an array programming library written in Haskell. Features include:

- **Rank polymorphism:** vectors, matrices, tensors and scalars all use the same API and functions and combine naturally, as the math gods intend.

- **Both value- and type- level shapes:** consistent functionality for accessing and transforming shape is provided at both value-level and type-level.

- **Dimensional agnosticism:** the granularity of an array is flexible with the same function able to be applied over rows, columns, over multiple dimensions at once, or at element-level.

- **Pure Haskell:** promoting a higher-kinded, ergonomic style of array programming, in idiomatic Haskell style.

The library is experimental and educational (at least for the authors) and likely to remain so. Collaboration is most welcome.

Known issue: GHC 9.10.3 interpretation
===

[Issue #1](https://github.com/tonyday567/numhask-array/issues/1) is **wontfix**. With GHC 9.10.3, loading NumHask.Array's source modules directly in GHCi or through `runghc -isrc` can return `[0,1]` instead of `[1,4]` for the issue's `F.indexes` example, or terminate with SIGSEGV or SIGBUS. The compiled control and all tested GHC 9.14.1 lanes return `[1,4]`. No NumHask.Array source workaround is planned; use compiled NumHask.Array or GHC 9.14.1 for this interpreted workflow.

The CI witness is `test/numhask-array-bug-issue1.hs`. The 9.10 lane runs it ten times in fresh interpreted processes and expects at least one wrong or crashing result; an all-correct run fails the witness so this wontfix decision is reviewed. The other compiler lanes require the exact result `[1,4]`.

Usage
===

Naming conventions clash with the prelude and with each other, so importing should be qualified.

``` haskell
import qualified NumHask.Array as A
import qualified NumHask.Array.Shape as S
import qualified NumHask.Array.Fixed as F

-- >>> a = F.range @[2,3,4]
-- >>> F.shape a
-- [2,3,4]
-- >>> pretty a
-- [[[0,1,2,3],
--   [4,5,6,7],
--   [8,9,10,11]],
--  [[12,13,14,15],
--   [16,17,18,19],
--   [20,21,22,23]]]

-- >>> a = A.range [2,3,4]
-- >>> F.shape a
-- [2,3,4]
-- >>> pretty a
-- [[[0,1,2,3],
--   [4,5,6,7],
--   [8,9,10,11]],
--  [[12,13,14,15],
--   [16,17,18,19],
--   [20,21,22,23]]]
```


Design notes
===

Haskell utility
---

The library attempts to be idiomatic Haskell and otherwise fit in with the language ecosystem. In particular, boxed Vectors are used as the array container to enforce immutability, permit lazy expression, and allow arbitrary element types.

Consistency of type- and value- level list algorithms.
---

The library is an attempt to provide a consistent approach to array programming whether or not array shape is held and computed at value-level or at type-level. 

The NumHask.Array.Shape module contains common list algorithms for value-level shapes (ie Int list operatorions) and type-level shapes (a type-level Nat list operations) that is as close to the same as possible. They cannot be identical because type and value programming in Haskell are very different languages. The [first-class-families](https://hackage.haskell.org/package/first-class-families) library was used to achieve this.

Is it safe?
---

NumHask.Array.Fixed arrays sit at around level 4.5 in [Justin Le's type safety heirarchy](https://blog.jle.im/entry/levels-of-type-safety-haskell-lists.html). They are designed with **static** type-safety in mind; a run-time error in shape or index computation is a bug. Typed shape information, however, is modelled on GHC.TypeNats with Nat and thus [Nat] being opaque types rather than inductively-structured. This makes compiler KnownNat and KnownNats discovery and proof witnessing problematic.

Instead of dependently-typed approaches, the library leans into switching from fixed to untyped shape representation if shape is not known at runtime. 

Is it fast?
---

Maybe. Does [vector](https://hackage.haskell.org/package/vector) streaming lead to efficient code? If it does then numhask-array should be able to access this efficiency.

If you have a bunch of continguous data in need of strictly simple array processing then there are plenty of faster array programming options out there, in Haskell and elsewhere. If you need close-to-the-metal performance, try:

- [hmatrix](https://hackage.haskell.org/package/hmatrix) provides bindings to [BLAS](https://en.wikipedia.org/wiki/Basic_Linear_Algebra_Subprograms) and 45 years of Fortran tweaking.
- [hasktorch](https://github.com/hasktorch/hasktorch) or [tensorflow](https://hackage.haskell.org/package/tensorflow) bindings to the might of the Python machince learning community.
- [massive](https://hackage.haskell.org/package/massiv) or  [accelerate](https://hackage.haskell.org/package/accelerate) for homegrown Haskell speed.
- [repa](https://hackage.haskell.org/package/repa) for archeology.
- [orthotope](https://hackage.haskell.org/package/orthotope) for a more APL treatment of the problem domain, and for unboxed vector usage. 

backpermute
---

As computational complexity increases, either in array programmimg or in connectivity to other problem domains, numhask-array performance is (one-day) expected to come into her own. Backpermute fusion is the secret sauce.

A canonical backpermute function is detailed in [Regular, Shape-polymorphic, Parallel Arrays in Haskell](https://benl.ouroborus.net/papers/2010-rarrays/repa-icfp2010.pdf) and would be implemented in numhask-array as:

> repa_backpermute f a = tabulate (f (shape a)) (index a . f)

The numhask-array backpermute splits the function application into two parts, the macro-shape change and the pre-indexing operation:

> numhask_array_backpermute f g a = tabulate (f (shape a)) (index a . g)

This, more general specification, should (one-day) allow more opportunities for the fusion rule to kick in:

> forall f f' g g' (a :: forall a. Array a)). backpermute f g (backpermute f' g' a) == backpermute (f . f') (g . g') a

Categorical completeness
---

numhask-array's shape operators are not an arbitrary bag of utilities. They are the structure maps of the free symmetric monoidal category with finite biproducts over finite index sets:

- `insertDim` is the diagonal / broadcast `A → A^k`.
- `deleteDim` is the discard / counit `A → I`.
- `takeDim` and `dropDim` are the two coproduct injections of a dimension split.
- `concatenate` is the codiagonal / copairing along an axis.
- `reorder`, `transpose`, `rotate` and `reverse` are the free-SMC braidings and affine reflections.
- `flatten` / `shapen` / `stridesOf` are the affine indexing maps.

Together these generate the deterministic array-shape core of APL, J, BQN and Uiua. numhask-array already implements Uiua's shape verbs in `~/haskell/huihua/`; see `loom/numhask-array-shape-census.md` for the full dictionary and `loom/numhask-array-circuit-census.md` for the array-level contraction story.

Type Ugliness
===

NumHask arrays are monstrous beasties, fierce but not conventional or conventionally attractive:

- type errors and information quickly explode in complexity and types can run to hundreds of lines. It's quite ugly.

- Constraints cannot be encapsulated in the function they originate and thus have to be propogated in line with usage. Type-level programming in Haskell is a good idea in search of some composition.



