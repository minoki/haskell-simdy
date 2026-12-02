-- |
-- Lane-wise 'Monoid' instances for SIMD vectors.
--
-- @(SIMD x, 'SIMDMonoid' a)@ implies @'Monoid' (x a)@, where @'mempty'@
-- has 'mempty' in every lane. This module re-exports the newtypes for which
-- 'SIMDMonoid' instances are provided.
module Data.Simdy.Monoid
  ( Semigroup (..)
  , Monoid (..)
  , SIMDSemigroup
  , SIMDMonoid
  , All (..)
  , Any (..)
  , Sum (..)
  , Product (..)
  ) where
import           Data.Monoid
import           Data.Simdy.Internal.Default (SIMDSemigroup, SIMDMonoid)
