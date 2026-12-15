The intended usage of this repo is that `Repl.hs` be loaded in GHCi.

In it are provided the following types and functions:

```haskell
-- * Core types

{- | Argument-valued infinite streams -}
Stream :: Type -> Type

{- | Argument-valued power series -}
Taylor :: Type -> Type


-- * Series of interest

-- ** Groupoid cardinalities

{- | Stream whose \(n\)th entry (indexing from \(0\)) is
    the groupoid cardinality of \(A/t^n\textbf{ -mod}\)
    as a power series in \(|A/t|^{ -1}\)
-}
eulers :: forall a. Num a => Stream (Taylor a)

{- | Groupoid cardinality of \(A\textbf{ -mod}\)
    as a power series in \(|A/t|^{ -1}\)
-}
euler :: forall a. Num a => Taylor a

-- ** Partition generating functions

{- | Generating function of partitions
    with parts not \(0\), \(n+1\), or \(n+2\) mod \(2n+3\)
    given input \(n\)
-}
ramanujans :: forall a. Num a => Int -> Taylor a

{- | Generating function of partitions -}
ramanujan :: forall a. Num a => Taylor a


-- * Auxiliary functions

{- | Indexing into streams -}
index :: forall a. Int -> Stream a -> a

{- | Both 'Stream' and 'Taylor' have 'ParEqable' instances.  
    'parEq' tests (partial) equality of the latter two inputs
    on the first former input many entries.
-}
parEq :: forall (t :: Type -> Type) a. ParEqable t => Int -> t a -> t a -> ParEq

{- | Dollar-store Euler product decomposition\;
    \(n\)th entry (indexing from \(0\)) of output is
    the unique \(a_n\) such that the input equals
    \(x \mapsto \prod_{n \in \omega,\ n \neq 0} (1 - a_n x^n)\).
    (Note that the first entry is always \(0\).)
-}
spec :: forall a. Num a => Taylor a -> Stream a 

{- | Both 'Stream' and 'Taylor' have 'ParCycable' instances.  
    'parCyc' tests (partial) cyclicity of the latter input
    on the first former input many entries.
    If @a@ is 'Show'able, then so is @'ParCyc' a@.
-}
parCyc :: forall (t :: Type -> Type) a. ParCycable t => Int -> t a -> ParCyc a

{- | Both 'Stream' and 'Taylor' have 'Truncable' instances. 
    Truncates latter input to first former input many terms
    for pretty-printing.
    If @a@ is 'Show'able, then so is @'Trunc' a@.
-}
trunc :: forall (t :: Type -> Type) a. Truncable t => Int -> t a -> Trunc a 
```

E.g., (with -XTypeApplications)

```haskell
-- * A003114

{- | Computing the first 25 terms of each avatar of A003114 -}
>>> trunc @_ @Int 25 euler
1, 1, 2, 3, 5, 7, 11, 15, 22, 30, 42, 56, 77, 101, 135, 176, 231, 297, 385, 490, 627, 792, 1002, 1255, 1575, ...
>>> trunc @_ @Int 25 ramanujan
1, 1, 2, 3, 5, 7, 11, 15, 22, 30, 42, 56, 77, 101, 135, 176, 231, 297, 385, 490, 627, 792, 1002, 1255, 1575, ...

{- | Verifying the equality of the first 25 terms of our two avatars of A003114 -}
>>> parEq @_ @Int 25 euler ramanujan
ParEq

{- | Computing the first 25 terms
    of the dollar-store Euler product decomposition
    of the groupoid cardinality avatar of A003114
-}
>>> trunc @_ @Int 25 $ spec ramanujan
0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, ...


-- *  A035939

{- | Computing the first 25 terms of each avatar of A035939 -}
>>> trunc @_ @Int 25 $ index 2 eulers
1, 1, 2, 2, 3, 4, 6, 7, 10, 12, 16, 19, 25, 30, 38, 46, 57, 68, 84, 99, 121, 143, 172, 202, 242, ...
>>> trunc @_ @Int 25 $ ramanujans 2
1, 1, 2, 2, 3, 4, 6, 7, 10, 12, 16, 19, 25, 30, 38, 46, 57, 68, 84, 99, 121, 143, 172, 202, 242, ...

{- | Verifying the equality of the first 25 terms of our two avatars of A03593 -}
>>> parEq @_ @Int 25 (index 2 eulers) (ramanujans 2)
ParEq

{- | Computing the first 25 terms
    of the dollar-store Euler product decomposition
    of the groupoid cardinality avatar of A035939
-}  
>>> trunc @_ @Int 25 $ spec (ramanujans 2)
0, 1, 1, 0, 0, 1, 1, 0, 1, 1, 0, 0, 1, 1, 0, 1, 1, 0, 0, 1, 1, 0, 1, 1, 0, ...

{- | Verifying the 7-cyclicity of the first 25 terms of
    the dollar-store Euler product decomposition
    of the groupoid cardinality avatar of A035939
-}
>>> parCyc @_ @Int 25 $ spec (ramanujans 2)
ParCyc 7 4 [0,1,1,0,0,1,1]
```
