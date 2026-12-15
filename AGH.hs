{-# LANGUAGE Haskell2010
  , BangPatterns
  , ScopedTypeVariables
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | Andrews-Gordon-Hall series (plural) -}
module AGH
  ( -- * Groupoid cardinalities
    eulers
  , euler
    -- * Partition generating functions
  , ramanujans
  , ramanujan
  ) where


-- + Imports

-- + From base:

import Prelude hiding
  ( iterate
  , repeat
  )

-- ++ (internal):

import Data.Stream
  ( Stream
      ( Cons )  
  , iterate
  , iterate'
  , repeat
  )

import qualified Data.Stream as Stream
  ( fold )

import Data.Taylor
  ( Taylor
  , unit
  , plus
  , shft
  , riemann
  )


-- * Groupoid cardinalities

{- | Stream whose \(n\)th entry (indexing from \(0\)) is
    the groupoid cardinality of \(A/t^n\textbf{ -mod}\)
    as a power series in \(|A/t|^{ -1}\)
-}
{-# INLINE eulers #-}
eulers :: forall a. Num a => Stream (Taylor a)
eulers =
    let eulers_a = iterate
          ( \ sta0 -> Stream.fold
              ( \ !n ks sta@(Cons _ sta') -> Cons
                  ( plus
                      ( unit )
                      ( shft
                          ( n * n )
                          ( Stream.fold
                              ( \ ta ki !i -> plus
                                  ( ta )
                                  ( shft
                                      ( 2 * n + 2 * i - 1 )
                                      ( riemann
                                          ( i )
                                          ( ki (i + 1) ) ) ) )
                              ( sta )
                              ( 1 ) ) ) ) 
                  ( ks sta' ) )
              ( iterate' (1 +) 1 )
              ( sta0 ) )
          ( repeat unit )
    in  Cons
          ( unit )
          ( fmap
              ( \ sta -> plus
                  ( unit )
                  ( Stream.fold
                      ( \ ta kn !n -> shft
                          ( 2 * n - 1 )
                          ( riemann
                              ( n )
                              ( plus
                                  ( ta )
                                  ( kn (n + 1) ) ) ) )
                      ( sta )
                      ( 1 ) ) )
              ( eulers_a ) )


{- | Groupoid cardinality of \(A\textbf{ -mod}\)   
    as a power series in \(|A/t|^{ -1}\)
-}
{-# INLINE euler #-}
euler :: forall a. Num a => Taylor a
euler =
    let euler_a = Stream.fold
          ( \ n ks ~(Cons _ sta') -> Cons
              ( riemann
                  ( n * n )
                  ( plus
                      ( unit )
                      ( shft
                          ( (n + 1) * (n + 1) )
                          ( Stream.fold
                              ( \ ta ki i -> plus
                                  ( foldr
                                      ( riemann )
                                      ( ta )
                                      [ 1 .. i ] )
                                  ( shft
                                      ( 2 * (n + i) + 1 )
                                      ( ki (i + 1) ) ) )
                              ( sta' )
                              ( 1 ) ) ) ) )
              ( ks sta' ) )
          ( iterate' (1 +) 1 )
          ( euler_a )
    in  plus
          ( unit )
          ( shft
              ( 1 * 1 )
              ( Stream.fold
                  ( \ ta ki !i -> plus
                      ( foldr
                          ( riemann )
                          ( ta )
                          [ 1 .. i ] )
                      ( shft
                          ( 2 * i + 1 )
                          ( ki (i + 1) ) ) )
                  ( euler_a )
                  ( 1 ) ) )

-- * Partition generating functions

{- | Generating function of partitions
    with parts not \(0\), \(n+1\), or \(n+2\) mod \(2n+3\)
    for input \(n\)
-}
{-# INLINE ramanujans #-}
ramanujans :: forall a. Num a => Int -> Taylor a
ramanujans = \ n -> plus unit $ Stream.fold (\ i ta ->
    let !i' = i `rem` (2 * n + 3)
    in  case (i' == 0) || (i' == n + 1) || (i' == n + 2) of
            True  -> shft 1 ta
            False -> shft 1 . riemann i $ plus unit ta
  ) $ iterate' (1 +) 1

{- | Generating function of partitions -}
{-# INLINE ramanujan #-}
ramanujan :: forall a. Num a => Taylor a
ramanujan = plus unit $ Stream.fold (\ i ta ->
    shft 1 . riemann i $ plus unit ta
  ) $ iterate' (1 +) 1
