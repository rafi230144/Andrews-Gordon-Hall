{-# LANGUAGE Haskell2010 #-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | Exports definitions with which to interact -}
module Repl
  ( eulers
  , euler
  , ramanujans
  , ramanujan
  , index
  , spec
  , parEq
  , parCyc
  , trunc
  ) where


-- + Imports

-- ++ (internal):

import AGH
  ( eulers
  , euler
  , ramanujans
  , ramanujan
  )

import Data.Taylor
  ( spec )

import Data.Stream
  ( index )

import Data.ParEq
  ( parEq )

import Data.ParCyc
  ( parCyc )

import Data.Trunc
  ( trunc )
