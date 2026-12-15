{-# LANGUAGE Haskell2010
  , BangPatterns
  , DerivingStrategies
  , GADTSyntax
  , InstanceSigs
  , KindSignatures
  , LambdaCase
  , PatternSynonyms
  , ScopedTypeVariables
  , StandaloneDeriving
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | Power series -}
module Data.Taylor
  ( -- * Power series
    Taylor
      ( Cont )
    -- * Basic arithmetic
  , zero
  , unit
  , scal
  , plus
  , shft
    -- * Summation along progressions
  , riemann
    -- * Poor man's Euler product
  , spec
  ) where


-- + Imports

-- ++ From base:

import Prelude hiding
  ( read )

import Data.Kind
  ( Type )

import qualified GHC.List as List
  ( build )

-- ++ (internal):

import Data.Stream
  ( Stream
  , iterate'
  )

import qualified Data.Stream as Stream
  ( build
  , fold
  )

import Data.Vec
  ( pattern Nil
  , pattern Con
  , read
  )

import qualified Data.Vec as Vec
  ( fromList
  , toList
  )

import Data.ParEq
  ( ParEq
      ( ParEq
      , Neq
      )
  , ParEqable
      ( parEq )
  )

import Data.ParCyc
  ( ParCyc
      ( ParCyc )
  , ParCycable
      ( parCyc )
  )

import Data.Trunc
  ( Trunc
      ( Trunc )
  , Truncable
      ( trunc )
  )


-- * Power series

data Taylor :: Type -> Type where
    Cont :: forall a. !a -> Taylor a -> Taylor a

instance ParEqable Taylor where
    {-# INLINE parEq #-}
    parEq :: forall a. Eq a => Int -> Taylor a -> Taylor a -> ParEq
    parEq =
        let parEq_r = \cases
                !_ 0 _              _              -> ParEq
                !m n (Cont a0 sa0') (Cont a1 sa1') -> case a0 == a1 of
                    False -> Neq m
                    True  -> parEq_r (m + 1) (n - 1) sa0' sa1'
        in  parEq_r 0

instance ParCycable Taylor where
    {-# INLINE parCyc #-}
    parCyc :: forall a. Eq a => Int -> Taylor a -> ParCyc a
    parCyc =
        let parCyc_r = \cases
                !l !i !va !_ 0 _            -> ParCyc l i va
                !l !i !va !t n (Cont a ta') -> let !a' = read va i in case a == a' of
                    True  -> parCyc_r l (
                        if l > i + 1 then i + 1 else 0
                      ) va (t + 1) (n - 1) ta'
                    False -> parCyc_r (t + 1) 0 (
                        Vec.fromList . foldr (:) [a] . take t . cycle $ Vec.toList va
                      ) (t + 1) (n - 1) ta'
        in  \cases
                0 _            -> ParCyc 0 0 Nil
                n (Cont a ta') -> parCyc_r 1 0 (Con a Nil) 1 (n - 1) ta'

instance Truncable Taylor where
    {-# INLINE trunc #-}
    trunc :: forall a. Int -> Taylor a -> Trunc a
    trunc =
        let trunc_r = \ g b -> \cases
                0 _            -> b
                n (Cont a ta') -> g a $ trunc_r g b (n - 1) ta'
        in  \ n0 ta -> Trunc $ List.build $ \ g b ->
                trunc_r g b n0 ta


-- * Basic arithmetic

zero :: forall a. Num a => Taylor a
zero = Cont 0 zero

unit :: forall a. Num a => Taylor a
unit = Cont 1 zero

scal :: forall a. Num a => a -> Taylor a -> Taylor a
scal = \ a0 (Cont a1 ta1') ->
    Cont (a0 * a1) $ scal a0 ta1'

plus :: forall a. Num a => Taylor a -> Taylor a -> Taylor a
plus = \ (Cont a0 ta0') (Cont a1 ta1') ->
    Cont (a0 + a1) $ plus ta0' ta1'

shft :: forall a. Num a => Int -> Taylor a -> Taylor a
shft = \cases
    0 ta -> ta
    n ta -> Cont 0 $ shft (n - 1) ta


-- * Summation along progressions

{-# INLINE riemann #-}
riemann :: forall a. Num a => Int -> Taylor a -> Taylor a
riemann = \ n ta ->
    let riemann_x = plus ta $ shft n riemann_x
    in  riemann_x


-- * Poor man's Euler product

{-# INLINE spec #-}
spec :: forall a. Num a => Taylor a -> Stream a
spec = \ (Cont _ ta0') -> Stream.build $ \ g -> g 0 $ Stream.fold (\ n k ta@(Cont a ta') ->
    g a . k . plus ta' . scal (negate a) $ shft (n - 1) ta
  ) (iterate' (1 +) 1) ta0'
