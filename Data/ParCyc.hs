{-# LANGUAGE Haskell2010
  , DerivingStrategies
  , GADTSyntax
  , KindSignatures
  , ScopedTypeVariables
  , StandaloneDeriving
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | Partial periodicity -}
module Data.ParCyc
  ( -- * Partial periodicity
    ParCyc
      ( ParCyc )
  , ParCycable
      ( parCyc )
  ) where


-- + Imports

-- ++ From base:

import Data.Kind
  ( Type )

-- ++ (internal):

import Data.Vec
  ( Vec )


-- * Partial periodicity

data ParCyc :: Type -> Type where
    ParCyc :: forall a. {-# UNPACK #-} !Int -> {-# UNPACK #-} !Int -> !(Vec a) -> ParCyc a

deriving stock instance forall a. Show a => Show (ParCyc a)

class ParCycable (t :: Type -> Type) where
    parCyc :: forall a. Eq a => Int -> t a -> ParCyc a
