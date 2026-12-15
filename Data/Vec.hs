{-# LANGUAGE Haskell2010
  , GADTSyntax
  , InstanceSigs
  , KindSignatures
  , LambdaCase
  , ScopedTypeVariables
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | Poor man's array -}
module Data.Vec
  ( -- * Poor man's array
    Vec
      ( Nil
      , Con
      )
    -- * PrimOps
  , write
  , read
    -- * 'Data.List.List' interconversion
  , fromList
  , toList
  ) where


-- + Imports

-- ++ From base:

import Prelude hiding
  ( read )

import Data.Kind
  ( Type )

import qualified GHC.List as List
  ( build )


-- * Poor man's array

data Vec :: Type -> Type where
    Nil :: forall a. Vec a
    Con :: forall a. !a -> !(Vec a) -> Vec a

instance forall a. Show a => Show (Vec a) where
    show :: Vec a -> String
    show = show . toList


-- * PrimOps

write :: forall a. Vec a -> Int -> a -> Vec a
write = \cases
    Nil         _ _  -> error "segfault o algo"
    (Con _ va') 0 a' -> Con a' va'
    (Con a va') n a' -> Con a (write va' (n - 1) a')

read :: forall a. Vec a -> Int -> a
read = \cases
    Nil         _ -> error "segfault o algo"
    (Con a _  ) 0 -> a
    (Con _ va') n -> read va' (n - 1)

-- * 'Data.List.List' interconversion

{-# INLINE fromList #-}
fromList :: forall a. [a] -> Vec a
fromList = foldr Con Nil

{-# INLINE toList #-}
toList :: forall a. Vec a -> [a]
toList =
    let toList_r = \cases
            _ b Nil         -> b
            g b (Con a va') -> g a (toList_r g b va')
    in  \ va -> List.build $ \ g b ->
            toList_r g b va
