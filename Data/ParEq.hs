{-# LANGUAGE Haskell2010
  , DerivingStrategies
  , GADTSyntax
  , KindSignatures
  , ScopedTypeVariables
  , StandaloneDeriving
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | Partial equality -}
module Data.ParEq
  ( -- * Partial equality
    ParEq
      ( ParEq
      , Neq
      )
  , ParEqable
      ( parEq )
  ) where


-- + Imports

-- ++ From base:

import Data.Kind
  ( Type )


-- * Partial equality

data ParEq where
    ParEq :: ParEq
    Neq :: !Int -> ParEq

deriving stock instance Show ParEq

class ParEqable (t :: Type -> Type) where
    parEq :: forall a. Eq a => Int -> t a -> t a -> ParEq
