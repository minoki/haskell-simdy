-- |
-- Lane-wise 'Semigroup' instances for SIMD vectors.
--
-- @(SIMD x, 'SIMDSemigroup' a)@ implies @'Semigroup' (x a)@, where @'<>'@ is
-- applied lane by lane. This module re-exports the newtypes for which
-- 'SIMDSemigroup' instances are provided.
module Data.Simdy.Semigroup
  ( Semigroup (..)
  , SIMDSemigroup
  , Min (..)
  , Max (..)
  , IEEEMin (..)
  , IEEEMax (..)
  , MinimumNumber (..)
  , MaximumNumber (..)
  , All (..)
  , Any (..)
  , Sum (..)
  , Product (..)
  ) where
import           Data.Semigroup
import           Data.Simdy.Internal.Class
import           Data.Simdy.Internal.Default (SIMDSemigroup)
