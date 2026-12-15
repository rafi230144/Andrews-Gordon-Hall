{-# LANGUAGE Haskell2010
  , BangPatterns
  , GADTSyntax
  , InstanceSigs
  , KindSignatures
  , LambdaCase
  , PatternSynonyms
  , RankNTypes
  , ScopedTypeVariables
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | Streams -}
module Data.Stream
  ( -- * Streams
    Stream
      ( Cons
      , head
      , tail
      )
    -- * Fold/build fusion
  , build
  , fold
    -- * Misc
  , index
  , iterate
  , iterate'
  , repeat
  ) where


-- + Imports

-- ++ From base:

import Prelude hiding
  ( head
  , tail
  , iterate
  , repeat
  , read
  )

import Data.Kind
  ( Type )

import qualified GHC.List as List
  ( build )

-- ++ (internal):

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


-- * Streams

data Stream :: Type -> Type where
    Cons :: forall a. { head :: a, tail :: Stream a } -> Stream a

instance Functor Stream where
    {-# INLINE fmap #-}
    fmap :: forall a0 a1. (a0 -> a1) -> Stream a0 -> Stream a1
    fmap = \ f ~(Cons a0 sa0') ->
        Cons (f a0) $ fmap f sa0'

instance ParEqable Stream where
    {-# INLINE parEq #-}
    parEq :: forall a. Eq a => Int -> Stream a -> Stream a -> ParEq
    parEq =
        let parEq_r = \cases
                _ 0 _              _              -> ParEq
                m n (Cons a0 sa0') (Cons a1 sa1') -> case a0 == a1 of
                    False -> Neq m
                    True  -> parEq_r (m + 1) (n - 1) sa0' sa1'
        in  parEq_r 0

instance ParCycable Stream where
    {-# INLINE parCyc #-}
    parCyc :: forall a. Eq a => Int -> Stream a -> ParCyc a
    parCyc =
        let parCyc_r = \cases
                !l !i !va !_ 0 _            -> ParCyc l i va
                !l !i !va !t n (Cons a ta') -> let !a' = read va i in case a == a' of
                    True  -> parCyc_r l (
                        if l > i + 1 then i + 1 else 0
                      ) va (t + 1) (n - 1) ta'
                    False -> parCyc_r (t + 1) 0 (
                        Vec.fromList . foldr (:) [a] . take t . cycle $ Vec.toList va
                      ) (t + 1) (n - 1) ta'
        in  \cases
                0 _            -> ParCyc 0 0 Nil
                n (Cons a ta') -> parCyc_r 1 0 (Con a Nil) 1 (n - 1) ta'

instance Truncable Stream where
    {-# INLINE trunc #-}
    trunc :: forall a. Int -> Stream a -> Trunc a
    trunc = \ n0 sa -> Trunc $ List.build $ \ g b -> fold (\ a k -> \case
        0 -> b
        n -> g a $ k (n - 1)
      ) sa n0


-- * Fold/build fusion

{-# INLINE [0] build #-}
build :: forall a. (forall b. (a -> b -> b) -> b) -> Stream a
build = \ x -> x Cons

{-# INLINE [0] fold #-}
fold :: forall a b. (a -> b -> b) -> Stream a -> b
fold = \ g ~(Cons a sa') ->
    g a $ fold g sa'

{-# RULES
    "fold/build"
        forall g (x :: forall b. (a -> b -> b) -> b).
            fold g (build x) = x g
#-}


-- * Misc

{-# INLINE index #-}
index :: forall a. Int -> Stream a -> a
index = \ n0 sa -> fold (\cases
    a _ 0 -> a
    _ k n -> k (n - 1)
  ) sa n0

{-# INLINE iterate #-}
iterate :: forall a. (a -> a) -> a -> Stream a
iterate =
    let iterate_r = \ g x a ->
            g a . iterate_r g x $ x a
    in  \ x a -> build $ \ g ->
            iterate_r g x a

{-# INLINE iterate' #-}
iterate' :: forall a. (a -> a) -> a -> Stream a
iterate' =
    let iterate'_r = \ g x !a ->
            g a . iterate'_r g x $ x a
    in  \ x a -> build $ \ g ->
            iterate'_r g x a

{-# INLINE repeat #-}
repeat :: forall a. a -> Stream a
repeat = iterate id
