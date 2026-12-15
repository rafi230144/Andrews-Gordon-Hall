{-# LANGUAGE Haskell2010
  , GADTSyntax
  , InstanceSigs
  , KindSignatures
  , ScopedTypeVariables
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | Pretty-printing finite lists -}
module Data.Trunc
  ( -- * Pretty-printing finite lists
    Trunc
      ( Trunc )
  , Truncable
      ( trunc )
  ) where


-- + Imports

-- ++ From base:

import Data.Kind
  ( Type )


-- * Pretty-printing finite lists

newtype Trunc :: Type -> Type where
    Trunc :: forall a. [a] -> Trunc a

instance forall a. Show a => Show (Trunc a) where
    {-# INLINE show #-}
    show :: Trunc a -> String
    show = \ (Trunc la) ->
        foldr (\ a b -> show a <> ", " <> b) "..." la

class Truncable (t :: Type -> Type) where
    trunc :: forall a. Int -> t a -> Trunc a
