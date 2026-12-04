-- This file was created by script/GenVL.hs. Do not edit by hand!
{-|
This module contains types and classes that use 512-bit vectors (x86 AVX-512).

In general, the types and classes exported from this module are not compatible with other modules with different vector lengths (i.e. "Data.Simdy.Internal.NoSIMD", "Data.Simdy.Internal.VL128", "Data.Simdy.Internal.VL256").
-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE UndecidableInstances #-}
module Data.Simdy.Internal.VL512
  ( module M
  , SIMD (horizontalFold)
  , SIMDElement
  , broadcast
  , liftSIMD
  , liftSIMD2
  , selectSIMD
  , SIMDEq
  , (==.)
  , (/=.)
  , SIMDOrd
  , (<.)
  , (<=.)
  , (>.)
  , (>=.)
  , SIMDNum
  , SIMDFractional
  , SIMDFloating
  , SIMDBoolean
  , SIMDBits
  , SIMDMinMax
  , SIMDFMA
  , SIMDSemigroup
  , SIMDMonoid
  , SIMDEnumFromZero
  , SIMDPrim
  , SIMDStorable
  , UnaryShuffle
  , BinaryShuffle
  , unaryShuffleX2
  , unaryShuffleX4
  , unaryShuffleX8
  , unaryShuffleX16
  , unaryShuffleX32
  , unaryShuffleX64
  , binaryShuffleX2
  , binaryShuffleX4
  , binaryShuffleX8
  , binaryShuffleX16
  , binaryShuffleX32
  , binaryShuffleX64
  , unaryShuffleWithX2
  , unaryShuffleWithX4
  , unaryShuffleWithX8
  , unaryShuffleWithX16
  , unaryShuffleWithX32
  , unaryShuffleWithX64
  , binaryShuffleWithX2
  , binaryShuffleWithX4
  , binaryShuffleWithX8
  , binaryShuffleWithX16
  , binaryShuffleWithX32
  , binaryShuffleWithX64
  ) where
import           Data.Bits (Bits)
import           Data.Coerce (coerce)
import           Data.Complex
import           Data.Default (Default)
import           Data.Functor.Identity
import           Data.Int
import           Data.Primitive
import           Data.Proxy (Proxy)
import           Data.Semigroup
import           Data.Simdy.Internal.Bits (Boolean, BitShift)
import           Data.Simdy.Internal.Class hiding (broadcast, liftSIMD, liftSIMD2)
import qualified Data.Simdy.Internal.Class as I
import           Data.Simdy.Internal.Shuffle
import           Data.Simdy.Internal.VL128 as M (X2 (..))
import           Data.Simdy.Internal.VL256 as M (X4 (..))
import           Data.Simdy.Internal.VL512.HalfVector ()
import           Data.Simdy.Internal.VL512.X16 as M
import           Data.Simdy.Internal.VL512.X32 as M
import           Data.Simdy.Internal.VL512.X64 as M
import           Data.Simdy.Internal.VL512.X8 as M
import           Data.Word
import           Foreign.Storable
import           Prelude hiding (not, (==), (/=), (<), (<=), (>), (>=))

-- | Constraint on element types that can be stored in SIMD vectors
-- (e.g. 'Int32', 'Float', 'Double').
--
-- An instance of 'SIMDElement' supports basic SIMD operations (pack\/unpack, broadcast, select, split\/join and shuffle).
class ( PackX2 X2 a
      , PackX4 X4 a
      , PackX8 X8 a
      , PackX16 X16 a
      , PackX32 X32 a
      , PackX64 X64 a
      , Broadcast X2 a
      , Broadcast X4 a
      , Broadcast X8 a
      , Broadcast X16 a
      , Broadcast X32 a
      , Broadcast X64 a
      , SplitShortVector X2 a
      , SplitShortVector X4 a
      , SplitShortVector X8 a
      , SplitShortVector X16 a
      , SplitShortVector X32 a
      , SplitShortVector X64 a
      , SelectableF X2 a
      , SelectableF X4 a
      , SelectableF X8 a
      , SelectableF X16 a
      , SelectableF X32 a
      , SelectableF X64 a
      , forall indices. UnaryShuffle indices X2 => UnaryShuffleT indices X2 a
      , forall indices. UnaryShuffle indices X4 => UnaryShuffleT indices X4 a
      , forall indices. UnaryShuffle indices X8 => UnaryShuffleT indices X8 a
      , forall indices. UnaryShuffle indices X16 => UnaryShuffleT indices X16 a
      , forall indices. UnaryShuffle indices X32 => UnaryShuffleT indices X32 a
      , forall indices. UnaryShuffle indices X64 => UnaryShuffleT indices X64 a
      , forall indices. BinaryShuffle indices X2 => BinaryShuffleT indices X2 a
      , forall indices. BinaryShuffle indices X4 => BinaryShuffleT indices X4 a
      , forall indices. BinaryShuffle indices X8 => BinaryShuffleT indices X8 a
      , forall indices. BinaryShuffle indices X16 => BinaryShuffleT indices X16 a
      , forall indices. BinaryShuffle indices X32 => BinaryShuffleT indices X32 a
      , forall indices. BinaryShuffle indices X64 => BinaryShuffleT indices X64 a
      ) => SIMDElement a
instance SIMDElement Bool
instance SIMDElement Int8
instance SIMDElement Int16
instance SIMDElement Int32
instance SIMDElement Int64
instance SIMDElement Word8
instance SIMDElement Word16
instance SIMDElement Word32
instance SIMDElement Word64
instance SIMDElement Float
instance SIMDElement Double
instance SIMDElement a => SIMDElement (Sum a)
instance SIMDElement a => SIMDElement (Product a)
instance SIMDElement a => SIMDElement (Min a)
instance SIMDElement a => SIMDElement (Max a)
instance SIMDElement a => SIMDElement (IEEEMin a)
instance SIMDElement a => SIMDElement (IEEEMax a)
instance SIMDElement a => SIMDElement (MinimumNumber a)
instance SIMDElement a => SIMDElement (MaximumNumber a)
instance SIMDElement All
instance SIMDElement Any
instance SIMDElement a => SIMDElement (Complex a)
instance (Default a, SIMDElement a) => SIMDElement (Maybe a)
instance SIMDElement ()
instance (SIMDElement a0, SIMDElement a1) => SIMDElement (a0, a1)
instance (SIMDElement a0, SIMDElement a1, SIMDElement a2) => SIMDElement (a0, a1, a2)
instance (SIMDElement a0, SIMDElement a1, SIMDElement a2, SIMDElement a3) => SIMDElement (a0, a1, a2, a3)
instance (SIMDElement a0, SIMDElement a1, SIMDElement a2, SIMDElement a3, SIMDElement a4) => SIMDElement (a0, a1, a2, a3, a4)
instance (SIMDElement a0, SIMDElement a1, SIMDElement a2, SIMDElement a3, SIMDElement a4, SIMDElement a5) => SIMDElement (a0, a1, a2, a3, a4, a5)

-- | Constraint for element types that support lane-wise equality comparison.
--
-- @('SIMD' x, 'SIMDEq' a)@ implies @'Equatable' (x a)@.
class ( Eq a
      , SIMDElement a
      , EquatableF X2 a
      , EquatableF X4 a
      , EquatableF X8 a
      , EquatableF X16 a
      , EquatableF X32 a
      , EquatableF X64 a
      ) => SIMDEq a
instance SIMDEq Int8
instance SIMDEq Int16
instance SIMDEq Int32
instance SIMDEq Int64
instance SIMDEq Word8
instance SIMDEq Word16
instance SIMDEq Word32
instance SIMDEq Word64
instance SIMDEq Float
instance SIMDEq Double
instance SIMDEq Bool
instance SIMDEq ()
instance (SIMDEq a0, SIMDEq a1) => SIMDEq (a0, a1)
instance (SIMDEq a0, SIMDEq a1, SIMDEq a2) => SIMDEq (a0, a1, a2)
instance (SIMDEq a0, SIMDEq a1, SIMDEq a2, SIMDEq a3) => SIMDEq (a0, a1, a2, a3)
instance (SIMDEq a0, SIMDEq a1, SIMDEq a2, SIMDEq a3, SIMDEq a4) => SIMDEq (a0, a1, a2, a3, a4)
instance (SIMDEq a0, SIMDEq a1, SIMDEq a2, SIMDEq a3, SIMDEq a4, SIMDEq a5) => SIMDEq (a0, a1, a2, a3, a4, a5)

-- | Constraint for element types that support lane-wise ordering comparison.
--
-- @('SIMD' x, 'SIMDOrd' a)@ implies @'Ordered' (x a)@.
class ( Ord a
      , SIMDEq a
      , OrderedF X2 a
      , OrderedF X4 a
      , OrderedF X8 a
      , OrderedF X16 a
      , OrderedF X32 a
      , OrderedF X64 a
      ) => SIMDOrd a
instance SIMDOrd Int8
instance SIMDOrd Int16
instance SIMDOrd Int32
instance SIMDOrd Int64
instance SIMDOrd Word8
instance SIMDOrd Word16
instance SIMDOrd Word32
instance SIMDOrd Word64
instance SIMDOrd Float
instance SIMDOrd Double

-- | Constraint for element types that support lane-wise arithmetic ('Num').
--
-- @('SIMD' x, 'SIMDNum' a)@ implies @'Num' (x a)@.
class ( Num a
      , SIMDElement a
      , NumF X2 a
      , NumF X4 a
      , NumF X8 a
      , NumF X16 a
      , NumF X32 a
      , NumF X64 a
      ) => SIMDNum a
instance SIMDNum Int8
instance SIMDNum Int16
instance SIMDNum Int32
instance SIMDNum Int64
instance SIMDNum Word8
instance SIMDNum Word16
instance SIMDNum Word32
instance SIMDNum Word64
instance SIMDNum Float
instance SIMDNum Double
-- instance (RealFloat a, SIMDNum a) => SIMDNum (Complex a)

-- | Constraint for element types that support lane-wise 'Fractional' operations.
--
-- @('SIMD' x, 'SIMDFractional' a)@ implies @'Fractional' (x a)@.
class ( Fractional a
      , SIMDNum a
      , FractionalF X2 a
      , FractionalF X4 a
      , FractionalF X8 a
      , FractionalF X16 a
      , FractionalF X32 a
      , FractionalF X64 a
      ) => SIMDFractional a
instance SIMDFractional Float
instance SIMDFractional Double
-- instance (RealFloat a, SIMDFractional a) => SIMDFractional (Complex a)

-- | Constraint for element types that support lane-wise 'Floating' operations.
--
-- @('SIMD' x, 'SIMDFloating' a)@ implies @'Floating' (x a)@.
class ( Floating a
      , SIMDFractional a
      , FloatingF X2 a
      , FloatingF X4 a
      , FloatingF X8 a
      , FloatingF X16 a
      , FloatingF X32 a
      , FloatingF X64 a
      ) => SIMDFloating a
instance SIMDFloating Float
instance SIMDFloating Double
-- instance (RealFloat a, SIMDFloating a) => SIMDFloating (Complex a)

-- | Constraint for element types that support lane-wise bitwise logic ('Boolean').
--
-- @('SIMD' x, 'SIMDBoolean' a)@ implies @'Boolean' (x a)@.
class ( Bits a
      , Boolean a
      , SIMDElement a
      , Boolean (X2 a)
      , Boolean (X4 a)
      , Boolean (X8 a)
      , Boolean (X16 a)
      , Boolean (X32 a)
      , Boolean (X64 a)
      ) => SIMDBoolean a
instance SIMDBoolean Bool
instance SIMDBoolean Int8
instance SIMDBoolean Int16
instance SIMDBoolean Int32
instance SIMDBoolean Int64
instance SIMDBoolean Word8
instance SIMDBoolean Word16
instance SIMDBoolean Word32
instance SIMDBoolean Word64

-- | Constraint for element types that support lane-wise bit shifts ('BitShift').
--
-- @('SIMD' x, 'SIMDBits' a)@ implies @'BitShift' (x a)@.
class ( Bits a
      , BitShift a
      , SIMDBoolean a
      , BitShift (X2 a)
      , BitShift (X4 a)
      , BitShift (X8 a)
      , BitShift (X16 a)
      , BitShift (X32 a)
      , BitShift (X64 a)
      ) => SIMDBits a
instance SIMDBits Int8
instance SIMDBits Int16
instance SIMDBits Int32
instance SIMDBits Int64
instance SIMDBits Word8
instance SIMDBits Word16
instance SIMDBits Word32
instance SIMDBits Word64

-- | Constraint for element types that support lane-wise 'MinMax'.
--
-- @('SIMD' x, 'SIMDMinMax' a)@ implies @'MinMax' (x a)@.
class ( MinMax a
      , SIMDElement a
      , MinMax (X2 a)
      , MinMax (X4 a)
      , MinMax (X8 a)
      , MinMax (X16 a)
      , MinMax (X32 a)
      , MinMax (X64 a)
      ) => SIMDMinMax a
instance SIMDMinMax Int8
instance SIMDMinMax Int16
instance SIMDMinMax Int32
instance SIMDMinMax Int64
instance SIMDMinMax Word8
instance SIMDMinMax Word16
instance SIMDMinMax Word32
instance SIMDMinMax Word64
instance SIMDMinMax Float
instance SIMDMinMax Double

-- | Constraint for element types that support lane-wise FMA in SIMD vectors.
--
-- @('SIMD' x, 'SIMDFMA' a)@ implies @'FusedMultiplyAdd' (x a)@.
class ( FusedMultiplyAdd a
      , SIMDNum a
      , FusedMultiplyAdd (X2 a)
      , FusedMultiplyAdd (X4 a)
      , FusedMultiplyAdd (X8 a)
      , FusedMultiplyAdd (X16 a)
      , FusedMultiplyAdd (X32 a)
      , FusedMultiplyAdd (X64 a)
      ) => SIMDFMA a
instance HasFMA => SIMDFMA Float
instance HasFMA => SIMDFMA Double

-- | Constraint for element types whose 'Semigroup' operation can be applied lane-wise.
--
-- @('SIMD' x, 'SIMDSemigroup' a)@ implies @'Semigroup' (x a)@.
class ( Semigroup a
      , SIMDElement a
      , Semigroup (X2 a)
      , Semigroup (X4 a)
      , Semigroup (X8 a)
      , Semigroup (X16 a)
      , Semigroup (X32 a)
      , Semigroup (X64 a)
      ) => SIMDSemigroup a
instance SIMDNum a => SIMDSemigroup (Sum a)
instance SIMDNum a => SIMDSemigroup (Product a)
instance (Ord a, SIMDMinMax a, MinMaxIsCompatibleWithOrd a) => SIMDSemigroup (Min a)
instance (Ord a, SIMDMinMax a, MinMaxIsCompatibleWithOrd a) => SIMDSemigroup (Max a)
instance SIMDMinMax a => SIMDSemigroup (IEEEMin a)
instance SIMDMinMax a => SIMDSemigroup (IEEEMax a)
instance SIMDMinMax a => SIMDSemigroup (MinimumNumber a)
instance SIMDMinMax a => SIMDSemigroup (MaximumNumber a)
instance SIMDSemigroup All
instance SIMDSemigroup Any
instance SIMDSemigroup ()
instance (SIMDSemigroup a0, SIMDSemigroup a1) => SIMDSemigroup (a0, a1)
instance (SIMDSemigroup a0, SIMDSemigroup a1, SIMDSemigroup a2) => SIMDSemigroup (a0, a1, a2)
instance (SIMDSemigroup a0, SIMDSemigroup a1, SIMDSemigroup a2, SIMDSemigroup a3) => SIMDSemigroup (a0, a1, a2, a3)
instance (SIMDSemigroup a0, SIMDSemigroup a1, SIMDSemigroup a2, SIMDSemigroup a3, SIMDSemigroup a4) => SIMDSemigroup (a0, a1, a2, a3, a4)

-- | Constraint for element types whose 'Monoid' operation can be applied lane-wise.
--
-- @('SIMD' x, 'SIMDMonoid' a)@ implies @'Monoid' (x a)@.
class ( Monoid a
      , SIMDSemigroup a
      , Monoid (X2 a)
      , Monoid (X4 a)
      , Monoid (X8 a)
      , Monoid (X16 a)
      , Monoid (X32 a)
      , Monoid (X64 a)
      ) => SIMDMonoid a
instance SIMDNum a => SIMDMonoid (Sum a)
instance SIMDNum a => SIMDMonoid (Product a)
instance (Ord a, Bounded a, SIMDMinMax a, MinMaxIsCompatibleWithOrd a) => SIMDMonoid (Min a)
instance (Ord a, Bounded a, SIMDMinMax a, MinMaxIsCompatibleWithOrd a) => SIMDMonoid (Max a)
instance SIMDMonoid All
instance SIMDMonoid Any
instance SIMDMonoid ()
instance (SIMDMonoid a0, SIMDMonoid a1) => SIMDMonoid (a0, a1)
instance (SIMDMonoid a0, SIMDMonoid a1, SIMDMonoid a2) => SIMDMonoid (a0, a1, a2)
instance (SIMDMonoid a0, SIMDMonoid a1, SIMDMonoid a2, SIMDMonoid a3) => SIMDMonoid (a0, a1, a2, a3)
instance (SIMDMonoid a0, SIMDMonoid a1, SIMDMonoid a2, SIMDMonoid a3, SIMDMonoid a4) => SIMDMonoid (a0, a1, a2, a3, a4)

-- | Constraint for element types that support generating @[0, 1, 2, ...]@ vectors
-- (used by @indexed@, @enumFromN@ and related functions).
class ( Num a
      , SIMDElement a
      , EnumFromZero X2 a
      , EnumFromZero X4 a
      , EnumFromZero X8 a
      , EnumFromZero X16 a
      , EnumFromZero X32 a
      , EnumFromZero X64 a
      ) => SIMDEnumFromZero a
instance SIMDEnumFromZero Int8
instance SIMDEnumFromZero Int16
instance SIMDEnumFromZero Int32
instance SIMDEnumFromZero Int64
instance SIMDEnumFromZero Word8
instance SIMDEnumFromZero Word16
instance SIMDEnumFromZero Word32
instance SIMDEnumFromZero Word64
instance SIMDEnumFromZero Float
instance SIMDEnumFromZero Double

-- | Constraint for element types that support reading\/writing via 'Data.Primitive.Prim'.
class ( Prim a
      , SIMDElement a
      , MultiPrim X2 a
      , MultiPrim X4 a
      , MultiPrim X8 a
      , MultiPrim X16 a
      , MultiPrim X32 a
      , MultiPrim X64 a
      ) => SIMDPrim a
instance SIMDPrim Int8
instance SIMDPrim Int16
instance SIMDPrim Int32
instance SIMDPrim Int64
instance SIMDPrim Word8
instance SIMDPrim Word16
instance SIMDPrim Word32
instance SIMDPrim Word64
instance SIMDPrim Float
instance SIMDPrim Double

-- | Constraint for element types that support reading\/writing via 'Foreign.Storable.Storable'.
class ( Storable a
      , SIMDElement a
      , MultiStorable X2 a
      , MultiStorable X4 a
      , MultiStorable X8 a
      , MultiStorable X16 a
      , MultiStorable X32 a
      , MultiStorable X64 a
      ) => SIMDStorable a
instance SIMDStorable Int8
instance SIMDStorable Int16
instance SIMDStorable Int32
instance SIMDStorable Int64
instance SIMDStorable Word8
instance SIMDStorable Word16
instance SIMDStorable Word32
instance SIMDStorable Word64
instance SIMDStorable Float
instance SIMDStorable Double

-- | SIMD vector types. @SIMD x@ implies that @x@
-- supports broadcasting, element-wise lifting, comparison, arithmetic, etc.
class ( KnownSIMDLength x
      , LiftConstructor x
      , BooleanReduction x
      , PackMask x
      , forall a. SIMDElement a => Broadcast x a
      , forall a b. (SIMDElement a, SIMDElement b) => LiftSIMD x a b
      , forall a b c. (SIMDElement a, SIMDElement b, SIMDElement c) => LiftSIMD2 x a b c
      , forall a. MaskIsLiftedBool x a
      , forall a. SIMDElement a => Selectable (x a)
      , forall a. SIMDElement a => LiftMaybe x a
      , forall a. SIMDEq a => Equatable (x a)
      , forall a. SIMDOrd a => Ordered (x a)
      , forall a. SIMDNum a => Num (x a)
      , forall a. SIMDFractional a => Fractional (x a)
      , forall a. SIMDFloating a => Floating (x a)
      , forall a. SIMDBoolean a => Boolean (x a)
      , forall a. SIMDBits a => BitShift (x a)
      , forall a. SIMDMinMax a => MinMax (x a)
      , forall a. SIMDFMA a => FusedMultiplyAdd (x a)
      , forall a. SIMDSemigroup a => Semigroup (x a)
      , forall a. SIMDMonoid a => Monoid (x a)
      , forall a. SIMDEnumFromZero a => EnumFromZero_ x a
      , forall a. SIMDEnumFromZero a => NumF x a
      , forall a. SIMDPrim a => MultiPrim x a
      , forall a. SIMDStorable a => MultiStorable x a
      , forall indices a. (SIMDElement a, UnaryShuffle indices x) => UnaryShuffleT indices x a
      , forall indices a. (SIMDElement a, BinaryShuffle indices x) => BinaryShuffleT indices x a
      ) => SIMD x where
  -- | Reduce all lanes of a SIMD vector using a binary combining function.
  -- The function is applied via recursive halving (splitting the vector in half
  -- and combining until a scalar remains).
  horizontalFold :: SIMDElement a => (forall xx. SIMD xx => xx a -> xx a -> xx a) -> x a -> a
instance SIMD Identity where
  horizontalFold _ = runIdentity
  {-# INLINE horizontalFold #-}
instance SIMD X2 where
  horizontalFold op !v = case splitShortVector v of (low, high) -> runIdentity (op low high)
  {-# INLINE horizontalFold #-}
instance SIMD X4 where
  horizontalFold op !v = case splitShortVector v of (low, high) -> horizontalFold op (op low high)
  {-# INLINE horizontalFold #-}
instance SIMD X8 where
  horizontalFold op !v = case splitShortVector v of (low, high) -> horizontalFold op (op low high)
  {-# INLINE horizontalFold #-}
instance SIMD X16 where
  horizontalFold op !v = case splitShortVector v of (low, high) -> horizontalFold op (op low high)
  {-# INLINE horizontalFold #-}
instance SIMD X32 where
  horizontalFold op !v = case splitShortVector v of (low, high) -> horizontalFold op (op low high)
  {-# INLINE horizontalFold #-}
instance SIMD X64 where
  horizontalFold op !v = case splitShortVector v of (low, high) -> horizontalFold op (op low high)
  {-# INLINE horizontalFold #-}

-- | Create a SIMD vector with all lanes set to the same value.
--
-- Conceptually, @'broadcast' x = mkX/N/ x x x ... x@.
broadcast :: (SIMD x, SIMDElement a) => a -> x a
broadcast = I.broadcast
{-# INLINE broadcast #-}

-- | Apply a scalar function element-wise to a SIMD vector.
--
-- In general, the resulting function does not use SIMD instructions.
liftSIMD :: (SIMD x, SIMDElement a, SIMDElement b) => (a -> b) -> x a -> x b
liftSIMD = I.liftSIMD
{-# INLINE [1] liftSIMD #-}

-- | Apply a binary scalar function element-wise to two SIMD vectors.
--
-- In general, the resulting function does not use SIMD instructions.
liftSIMD2 :: (SIMD x, SIMDElement a, SIMDElement b, SIMDElement c) => (a -> b -> c) -> x a -> x b -> x c
liftSIMD2 = I.liftSIMD2
{-# INLINE [1] liftSIMD2 #-}

-- | Lane-wise conditional selection
--
-- @selectSIMD mask trueVec falseVec@ picks lanes from @trueVec@ where
-- the mask is true and from @falseVec@ where it is false.
selectSIMD :: (SIMD x, SIMDElement a)
           => x Bool -- ^ condition
           -> x a -- ^ then-expression
           -> x a -- ^ else-expression
           -> x a
selectSIMD = select
{-# INLINE selectSIMD #-}

infix 4 ==., /=.

(==.) :: (SIMD x, SIMDEq a) => x a -> x a -> x Bool
(==.) = (==)
{-# INLINE (==.) #-}

(/=.) :: (SIMD x, SIMDEq a) => x a -> x a -> x Bool
(/=.) = (/=)
{-# INLINE (/=.) #-}

infix 4 <., <=., >., >=.

(<.) :: (SIMD x, SIMDOrd a) => x a -> x a -> x Bool
(<.) = (<)
{-# INLINE (<.) #-}

(<=.) :: (SIMD x, SIMDOrd a) => x a -> x a -> x Bool
(<=.) = (<=)
{-# INLINE (<=.) #-}

(>.) :: (SIMD x, SIMDOrd a) => x a -> x a -> x Bool
(>.) = (>)
{-# INLINE (>.) #-}

(>=.) :: (SIMD x, SIMDOrd a) => x a -> x a -> x Bool
(>=.) = (>=)
{-# INLINE (>=.) #-}

-- | @UnaryShuffle indices x@ says that @indices@ is a valid unary shuffle for
-- the vector type @x@, for every element type supported by the backend.
--
-- Together with 'SIMDElement' it implies @'UnaryShuffleT' indices x a@ for any
-- element type @a@; see the superclasses of 'SIMDElement' and 'SIMD'.
type UnaryShuffle indices x
  = ( UnaryShuffleFor x indices
    , UnaryShuffleT indices x Int8
    , UnaryShuffleT indices x Int16
    , UnaryShuffleT indices x Int32
    , UnaryShuffleT indices x Int64
    , UnaryShuffleT indices x Word8
    , UnaryShuffleT indices x Word16
    , UnaryShuffleT indices x Word32
    , UnaryShuffleT indices x Word64
    , UnaryShuffleT indices x Float
    , UnaryShuffleT indices x Double
    , UnaryShuffleT indices x Bool
    , UnaryShuffleT indices x ()
    )

-- | @BinaryShuffle indices x@ says that @indices@ is a valid binary shuffle for
-- the vector type @x@, for every element type supported by the backend.
--
-- See 'UnaryShuffle'.
type BinaryShuffle indices x
  = ( BinaryShuffleFor x indices
    , BinaryShuffleT indices x Int8
    , BinaryShuffleT indices x Int16
    , BinaryShuffleT indices x Int32
    , BinaryShuffleT indices x Int64
    , BinaryShuffleT indices x Word8
    , BinaryShuffleT indices x Word16
    , BinaryShuffleT indices x Word32
    , BinaryShuffleT indices x Word64
    , BinaryShuffleT indices x Float
    , BinaryShuffleT indices x Double
    , BinaryShuffleT indices x Bool
    , BinaryShuffleT indices x ()
    )

-- | Rearrange the 2 lanes of a vector. The type-level tuple @t@ gives,
-- for each output lane, the index (@0..1@) of the input lane to take.
unaryShuffleX2 :: X2 a -> forall t -> UnaryShuffleT (Tuple2ToList t) X2 a => X2 a
unaryShuffleX2 v t = unaryShuffle @(Tuple2ToList t) v
{-# INLINE unaryShuffleX2 #-}

-- | Rearrange the 4 lanes of a vector. The type-level tuple @t@ gives,
-- for each output lane, the index (@0..3@) of the input lane to take.
unaryShuffleX4 :: X4 a -> forall t -> UnaryShuffleT (Tuple4ToList t) X4 a => X4 a
unaryShuffleX4 v t = unaryShuffle @(Tuple4ToList t) v
{-# INLINE unaryShuffleX4 #-}

-- | Rearrange the 8 lanes of a vector. The type-level tuple @t@ gives,
-- for each output lane, the index (@0..7@) of the input lane to take.
unaryShuffleX8 :: X8 a -> forall t -> UnaryShuffleT (Tuple8ToList t) X8 a => X8 a
unaryShuffleX8 v t = unaryShuffle @(Tuple8ToList t) v
{-# INLINE unaryShuffleX8 #-}

-- | Rearrange the 16 lanes of a vector. The type-level tuple @t@ gives,
-- for each output lane, the index (@0..15@) of the input lane to take.
unaryShuffleX16 :: X16 a -> forall t -> UnaryShuffleT (Tuple16ToList t) X16 a => X16 a
unaryShuffleX16 v t = unaryShuffle @(Tuple16ToList t) v
{-# INLINE unaryShuffleX16 #-}

-- | Rearrange the 32 lanes of a vector. The type-level tuple @t@ gives,
-- for each output lane, the index (@0..31@) of the input lane to take.
unaryShuffleX32 :: X32 a -> forall t -> UnaryShuffleT (Tuple32ToList t) X32 a => X32 a
unaryShuffleX32 v t = unaryShuffle @(Tuple32ToList t) v
{-# INLINE unaryShuffleX32 #-}

-- | Rearrange the 64 lanes of a vector. The type-level tuple @t@ gives,
-- for each output lane, the index (@0..63@) of the input lane to take.
unaryShuffleX64 :: X64 a -> forall t -> UnaryShuffleT (Tuple64ToList t) X64 a => X64 a
unaryShuffleX64 v t = unaryShuffle @(Tuple64ToList t) v
{-# INLINE unaryShuffleX64 #-}

-- | Select lanes from the concatenation of two 2-lane vectors. The type-level
-- tuple @t@ gives, for each output lane, an index: @0..1@ refers to the first
-- vector and @2..3@ to the second.
binaryShuffleX2 :: X2 a -> X2 a -> forall t -> BinaryShuffleT (Tuple2ToList t) X2 a => X2 a
binaryShuffleX2 u v t = binaryShuffle @(Tuple2ToList t) u v
{-# INLINE binaryShuffleX2 #-}

-- | Select lanes from the concatenation of two 4-lane vectors. The type-level
-- tuple @t@ gives, for each output lane, an index: @0..3@ refers to the first
-- vector and @4..7@ to the second.
binaryShuffleX4 :: X4 a -> X4 a -> forall t -> BinaryShuffleT (Tuple4ToList t) X4 a => X4 a
binaryShuffleX4 u v t = binaryShuffle @(Tuple4ToList t) u v
{-# INLINE binaryShuffleX4 #-}

-- | Select lanes from the concatenation of two 8-lane vectors. The type-level
-- tuple @t@ gives, for each output lane, an index: @0..7@ refers to the first
-- vector and @8..15@ to the second.
binaryShuffleX8 :: X8 a -> X8 a -> forall t -> BinaryShuffleT (Tuple8ToList t) X8 a => X8 a
binaryShuffleX8 u v t = binaryShuffle @(Tuple8ToList t) u v
{-# INLINE binaryShuffleX8 #-}

-- | Select lanes from the concatenation of two 16-lane vectors. The type-level
-- tuple @t@ gives, for each output lane, an index: @0..15@ refers to the first
-- vector and @16..31@ to the second.
binaryShuffleX16 :: X16 a -> X16 a -> forall t -> BinaryShuffleT (Tuple16ToList t) X16 a => X16 a
binaryShuffleX16 u v t = binaryShuffle @(Tuple16ToList t) u v
{-# INLINE binaryShuffleX16 #-}

-- | Select lanes from the concatenation of two 32-lane vectors. The type-level
-- tuple @t@ gives, for each output lane, an index: @0..31@ refers to the first
-- vector and @32..63@ to the second.
binaryShuffleX32 :: X32 a -> X32 a -> forall t -> BinaryShuffleT (Tuple32ToList t) X32 a => X32 a
binaryShuffleX32 u v t = binaryShuffle @(Tuple32ToList t) u v
{-# INLINE binaryShuffleX32 #-}

-- | Select lanes from the concatenation of two 64-lane vectors. The type-level
-- tuple @t@ gives, for each output lane, an index: @0..63@ refers to the first
-- vector and @64..127@ to the second.
binaryShuffleX64 :: X64 a -> X64 a -> forall t -> BinaryShuffleT (Tuple64ToList t) X64 a => X64 a
binaryShuffleX64 u v t = binaryShuffle @(Tuple64ToList t) u v
{-# INLINE binaryShuffleX64 #-}

-- | Rearrange the 2 lanes of a vector. The indices are given by a function
-- that maps a tuple of input-lane proxies to a tuple of output-lane proxies.
-- The function is never called; only its type is used.
unaryShuffleWithX2 :: forall i0 i1 a. UnaryShuffleT '[i0, i1] X2 a => ((Proxy 0, Proxy 1) -> (Proxy i0, Proxy i1)) -> X2 a -> X2 a
unaryShuffleWithX2 _ = unaryShuffle @'[i0, i1]
{-# INLINE unaryShuffleWithX2 #-}

-- | Rearrange the 4 lanes of a vector. The indices are given by a function
-- that maps a tuple of input-lane proxies to a tuple of output-lane proxies.
-- The function is never called; only its type is used.
unaryShuffleWithX4 :: forall i0 i1 i2 i3 a. UnaryShuffleT '[i0, i1, i2, i3] X4 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3)) -> X4 a -> X4 a
unaryShuffleWithX4 _ = unaryShuffle @'[i0, i1, i2, i3]
{-# INLINE unaryShuffleWithX4 #-}

-- | Rearrange the 8 lanes of a vector. The indices are given by a function
-- that maps a tuple of input-lane proxies to a tuple of output-lane proxies.
-- The function is never called; only its type is used.
unaryShuffleWithX8 :: forall i0 i1 i2 i3 i4 i5 i6 i7 a. UnaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7] X8 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3, Proxy 4, Proxy 5, Proxy 6, Proxy 7) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3, Proxy i4, Proxy i5, Proxy i6, Proxy i7)) -> X8 a -> X8 a
unaryShuffleWithX8 _ = unaryShuffle @'[i0, i1, i2, i3, i4, i5, i6, i7]
{-# INLINE unaryShuffleWithX8 #-}

-- | Rearrange the 16 lanes of a vector. The indices are given by a function
-- that maps a tuple of input-lane proxies to a tuple of output-lane proxies.
-- The function is never called; only its type is used.
unaryShuffleWithX16 :: forall i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 i13 i14 i15 a. UnaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15] X16 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3, Proxy 4, Proxy 5, Proxy 6, Proxy 7, Proxy 8, Proxy 9, Proxy 10, Proxy 11, Proxy 12, Proxy 13, Proxy 14, Proxy 15) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3, Proxy i4, Proxy i5, Proxy i6, Proxy i7, Proxy i8, Proxy i9, Proxy i10, Proxy i11, Proxy i12, Proxy i13, Proxy i14, Proxy i15)) -> X16 a -> X16 a
unaryShuffleWithX16 _ = unaryShuffle @'[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15]
{-# INLINE unaryShuffleWithX16 #-}

-- | Rearrange the 32 lanes of a vector. The indices are given by a function
-- that maps a tuple of input-lane proxies to a tuple of output-lane proxies.
-- The function is never called; only its type is used.
unaryShuffleWithX32 :: forall i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 i13 i14 i15 i16 i17 i18 i19 i20 i21 i22 i23 i24 i25 i26 i27 i28 i29 i30 i31 a. UnaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] X32 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3, Proxy 4, Proxy 5, Proxy 6, Proxy 7, Proxy 8, Proxy 9, Proxy 10, Proxy 11, Proxy 12, Proxy 13, Proxy 14, Proxy 15, Proxy 16, Proxy 17, Proxy 18, Proxy 19, Proxy 20, Proxy 21, Proxy 22, Proxy 23, Proxy 24, Proxy 25, Proxy 26, Proxy 27, Proxy 28, Proxy 29, Proxy 30, Proxy 31) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3, Proxy i4, Proxy i5, Proxy i6, Proxy i7, Proxy i8, Proxy i9, Proxy i10, Proxy i11, Proxy i12, Proxy i13, Proxy i14, Proxy i15, Proxy i16, Proxy i17, Proxy i18, Proxy i19, Proxy i20, Proxy i21, Proxy i22, Proxy i23, Proxy i24, Proxy i25, Proxy i26, Proxy i27, Proxy i28, Proxy i29, Proxy i30, Proxy i31)) -> X32 a -> X32 a
unaryShuffleWithX32 _ = unaryShuffle @'[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31]
{-# INLINE unaryShuffleWithX32 #-}

-- | Rearrange the 64 lanes of a vector. The indices are given by a function
-- that maps a tuple of input-lane proxies to a tuple of output-lane proxies.
-- The function is never called; only its type is used.
unaryShuffleWithX64 :: forall i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 i13 i14 i15 i16 i17 i18 i19 i20 i21 i22 i23 i24 i25 i26 i27 i28 i29 i30 i31 i32 i33 i34 i35 i36 i37 i38 i39 i40 i41 i42 i43 i44 i45 i46 i47 i48 i49 i50 i51 i52 i53 i54 i55 i56 i57 i58 i59 i60 i61 i62 i63 a. UnaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3, Proxy 4, Proxy 5, Proxy 6, Proxy 7, Proxy 8, Proxy 9, Proxy 10, Proxy 11, Proxy 12, Proxy 13, Proxy 14, Proxy 15, Proxy 16, Proxy 17, Proxy 18, Proxy 19, Proxy 20, Proxy 21, Proxy 22, Proxy 23, Proxy 24, Proxy 25, Proxy 26, Proxy 27, Proxy 28, Proxy 29, Proxy 30, Proxy 31, Proxy 32, Proxy 33, Proxy 34, Proxy 35, Proxy 36, Proxy 37, Proxy 38, Proxy 39, Proxy 40, Proxy 41, Proxy 42, Proxy 43, Proxy 44, Proxy 45, Proxy 46, Proxy 47, Proxy 48, Proxy 49, Proxy 50, Proxy 51, Proxy 52, Proxy 53, Proxy 54, Proxy 55, Proxy 56, Proxy 57, Proxy 58, Proxy 59, Proxy 60, Proxy 61, Proxy 62, Proxy 63) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3, Proxy i4, Proxy i5, Proxy i6, Proxy i7, Proxy i8, Proxy i9, Proxy i10, Proxy i11, Proxy i12, Proxy i13, Proxy i14, Proxy i15, Proxy i16, Proxy i17, Proxy i18, Proxy i19, Proxy i20, Proxy i21, Proxy i22, Proxy i23, Proxy i24, Proxy i25, Proxy i26, Proxy i27, Proxy i28, Proxy i29, Proxy i30, Proxy i31, Proxy i32, Proxy i33, Proxy i34, Proxy i35, Proxy i36, Proxy i37, Proxy i38, Proxy i39, Proxy i40, Proxy i41, Proxy i42, Proxy i43, Proxy i44, Proxy i45, Proxy i46, Proxy i47, Proxy i48, Proxy i49, Proxy i50, Proxy i51, Proxy i52, Proxy i53, Proxy i54, Proxy i55, Proxy i56, Proxy i57, Proxy i58, Proxy i59, Proxy i60, Proxy i61, Proxy i62, Proxy i63)) -> X64 a -> X64 a
unaryShuffleWithX64 _ = unaryShuffle @'[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]
{-# INLINE unaryShuffleWithX64 #-}

-- | Select lanes from the concatenation of two 2-lane vectors. The indices are
-- given by a function that takes the lane proxies of the first and second vectors
-- and returns a tuple of output-lane proxies.
-- The function is never called; only its type is used.
binaryShuffleWithX2 :: forall i0 i1 a. BinaryShuffleT '[i0, i1] X2 a => ((Proxy 0, Proxy 1) -> (Proxy 2, Proxy 3) -> (Proxy i0, Proxy i1)) -> X2 a -> X2 a -> X2 a
binaryShuffleWithX2 _ = binaryShuffle @'[i0, i1]
{-# INLINE binaryShuffleWithX2 #-}

-- | Select lanes from the concatenation of two 4-lane vectors. The indices are
-- given by a function that takes the lane proxies of the first and second vectors
-- and returns a tuple of output-lane proxies.
-- The function is never called; only its type is used.
binaryShuffleWithX4 :: forall i0 i1 i2 i3 a. BinaryShuffleT '[i0, i1, i2, i3] X4 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3) -> (Proxy 4, Proxy 5, Proxy 6, Proxy 7) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3)) -> X4 a -> X4 a -> X4 a
binaryShuffleWithX4 _ = binaryShuffle @'[i0, i1, i2, i3]
{-# INLINE binaryShuffleWithX4 #-}

-- | Select lanes from the concatenation of two 8-lane vectors. The indices are
-- given by a function that takes the lane proxies of the first and second vectors
-- and returns a tuple of output-lane proxies.
-- The function is never called; only its type is used.
binaryShuffleWithX8 :: forall i0 i1 i2 i3 i4 i5 i6 i7 a. BinaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7] X8 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3, Proxy 4, Proxy 5, Proxy 6, Proxy 7) -> (Proxy 8, Proxy 9, Proxy 10, Proxy 11, Proxy 12, Proxy 13, Proxy 14, Proxy 15) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3, Proxy i4, Proxy i5, Proxy i6, Proxy i7)) -> X8 a -> X8 a -> X8 a
binaryShuffleWithX8 _ = binaryShuffle @'[i0, i1, i2, i3, i4, i5, i6, i7]
{-# INLINE binaryShuffleWithX8 #-}

-- | Select lanes from the concatenation of two 16-lane vectors. The indices are
-- given by a function that takes the lane proxies of the first and second vectors
-- and returns a tuple of output-lane proxies.
-- The function is never called; only its type is used.
binaryShuffleWithX16 :: forall i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 i13 i14 i15 a. BinaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15] X16 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3, Proxy 4, Proxy 5, Proxy 6, Proxy 7, Proxy 8, Proxy 9, Proxy 10, Proxy 11, Proxy 12, Proxy 13, Proxy 14, Proxy 15) -> (Proxy 16, Proxy 17, Proxy 18, Proxy 19, Proxy 20, Proxy 21, Proxy 22, Proxy 23, Proxy 24, Proxy 25, Proxy 26, Proxy 27, Proxy 28, Proxy 29, Proxy 30, Proxy 31) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3, Proxy i4, Proxy i5, Proxy i6, Proxy i7, Proxy i8, Proxy i9, Proxy i10, Proxy i11, Proxy i12, Proxy i13, Proxy i14, Proxy i15)) -> X16 a -> X16 a -> X16 a
binaryShuffleWithX16 _ = binaryShuffle @'[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15]
{-# INLINE binaryShuffleWithX16 #-}

-- | Select lanes from the concatenation of two 32-lane vectors. The indices are
-- given by a function that takes the lane proxies of the first and second vectors
-- and returns a tuple of output-lane proxies.
-- The function is never called; only its type is used.
binaryShuffleWithX32 :: forall i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 i13 i14 i15 i16 i17 i18 i19 i20 i21 i22 i23 i24 i25 i26 i27 i28 i29 i30 i31 a. BinaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] X32 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3, Proxy 4, Proxy 5, Proxy 6, Proxy 7, Proxy 8, Proxy 9, Proxy 10, Proxy 11, Proxy 12, Proxy 13, Proxy 14, Proxy 15, Proxy 16, Proxy 17, Proxy 18, Proxy 19, Proxy 20, Proxy 21, Proxy 22, Proxy 23, Proxy 24, Proxy 25, Proxy 26, Proxy 27, Proxy 28, Proxy 29, Proxy 30, Proxy 31) -> (Proxy 32, Proxy 33, Proxy 34, Proxy 35, Proxy 36, Proxy 37, Proxy 38, Proxy 39, Proxy 40, Proxy 41, Proxy 42, Proxy 43, Proxy 44, Proxy 45, Proxy 46, Proxy 47, Proxy 48, Proxy 49, Proxy 50, Proxy 51, Proxy 52, Proxy 53, Proxy 54, Proxy 55, Proxy 56, Proxy 57, Proxy 58, Proxy 59, Proxy 60, Proxy 61, Proxy 62, Proxy 63) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3, Proxy i4, Proxy i5, Proxy i6, Proxy i7, Proxy i8, Proxy i9, Proxy i10, Proxy i11, Proxy i12, Proxy i13, Proxy i14, Proxy i15, Proxy i16, Proxy i17, Proxy i18, Proxy i19, Proxy i20, Proxy i21, Proxy i22, Proxy i23, Proxy i24, Proxy i25, Proxy i26, Proxy i27, Proxy i28, Proxy i29, Proxy i30, Proxy i31)) -> X32 a -> X32 a -> X32 a
binaryShuffleWithX32 _ = binaryShuffle @'[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31]
{-# INLINE binaryShuffleWithX32 #-}

-- | Select lanes from the concatenation of two 64-lane vectors. The indices are
-- given by a function that takes the lane proxies of the first and second vectors
-- and returns a tuple of output-lane proxies.
-- The function is never called; only its type is used.
binaryShuffleWithX64 :: forall i0 i1 i2 i3 i4 i5 i6 i7 i8 i9 i10 i11 i12 i13 i14 i15 i16 i17 i18 i19 i20 i21 i22 i23 i24 i25 i26 i27 i28 i29 i30 i31 i32 i33 i34 i35 i36 i37 i38 i39 i40 i41 i42 i43 i44 i45 i46 i47 i48 i49 i50 i51 i52 i53 i54 i55 i56 i57 i58 i59 i60 i61 i62 i63 a. BinaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 a => ((Proxy 0, Proxy 1, Proxy 2, Proxy 3, Proxy 4, Proxy 5, Proxy 6, Proxy 7, Proxy 8, Proxy 9, Proxy 10, Proxy 11, Proxy 12, Proxy 13, Proxy 14, Proxy 15, Proxy 16, Proxy 17, Proxy 18, Proxy 19, Proxy 20, Proxy 21, Proxy 22, Proxy 23, Proxy 24, Proxy 25, Proxy 26, Proxy 27, Proxy 28, Proxy 29, Proxy 30, Proxy 31, Proxy 32, Proxy 33, Proxy 34, Proxy 35, Proxy 36, Proxy 37, Proxy 38, Proxy 39, Proxy 40, Proxy 41, Proxy 42, Proxy 43, Proxy 44, Proxy 45, Proxy 46, Proxy 47, Proxy 48, Proxy 49, Proxy 50, Proxy 51, Proxy 52, Proxy 53, Proxy 54, Proxy 55, Proxy 56, Proxy 57, Proxy 58, Proxy 59, Proxy 60, Proxy 61, Proxy 62, Proxy 63) -> (Proxy 64, Proxy 65, Proxy 66, Proxy 67, Proxy 68, Proxy 69, Proxy 70, Proxy 71, Proxy 72, Proxy 73, Proxy 74, Proxy 75, Proxy 76, Proxy 77, Proxy 78, Proxy 79, Proxy 80, Proxy 81, Proxy 82, Proxy 83, Proxy 84, Proxy 85, Proxy 86, Proxy 87, Proxy 88, Proxy 89, Proxy 90, Proxy 91, Proxy 92, Proxy 93, Proxy 94, Proxy 95, Proxy 96, Proxy 97, Proxy 98, Proxy 99, Proxy 100, Proxy 101, Proxy 102, Proxy 103, Proxy 104, Proxy 105, Proxy 106, Proxy 107, Proxy 108, Proxy 109, Proxy 110, Proxy 111, Proxy 112, Proxy 113, Proxy 114, Proxy 115, Proxy 116, Proxy 117, Proxy 118, Proxy 119, Proxy 120, Proxy 121, Proxy 122, Proxy 123, Proxy 124, Proxy 125, Proxy 126, Proxy 127) -> (Proxy i0, Proxy i1, Proxy i2, Proxy i3, Proxy i4, Proxy i5, Proxy i6, Proxy i7, Proxy i8, Proxy i9, Proxy i10, Proxy i11, Proxy i12, Proxy i13, Proxy i14, Proxy i15, Proxy i16, Proxy i17, Proxy i18, Proxy i19, Proxy i20, Proxy i21, Proxy i22, Proxy i23, Proxy i24, Proxy i25, Proxy i26, Proxy i27, Proxy i28, Proxy i29, Proxy i30, Proxy i31, Proxy i32, Proxy i33, Proxy i34, Proxy i35, Proxy i36, Proxy i37, Proxy i38, Proxy i39, Proxy i40, Proxy i41, Proxy i42, Proxy i43, Proxy i44, Proxy i45, Proxy i46, Proxy i47, Proxy i48, Proxy i49, Proxy i50, Proxy i51, Proxy i52, Proxy i53, Proxy i54, Proxy i55, Proxy i56, Proxy i57, Proxy i58, Proxy i59, Proxy i60, Proxy i61, Proxy i62, Proxy i63)) -> X64 a -> X64 a -> X64 a
binaryShuffleWithX64 _ = binaryShuffle @'[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]
{-# INLINE binaryShuffleWithX64 #-}

{-# RULES
"liftSIMD/Sum/X2"
  liftSIMD coerce = mkSum @X2
"liftSIMD/Sum/X4"
  liftSIMD coerce = mkSum @X4
"liftSIMD/Sum/X8"
  liftSIMD coerce = mkSum @X8
"liftSIMD/Sum/X16"
  liftSIMD coerce = mkSum @X16
"liftSIMD/Sum/X32"
  liftSIMD coerce = mkSum @X32
"liftSIMD/Sum/X64"
  liftSIMD coerce = mkSum @X64
"liftSIMD/getSum/X2"
  liftSIMD coerce = getSum' @X2
"liftSIMD/getSum/X4"
  liftSIMD coerce = getSum' @X4
"liftSIMD/getSum/X8"
  liftSIMD coerce = getSum' @X8
"liftSIMD/getSum/X16"
  liftSIMD coerce = getSum' @X16
"liftSIMD/getSum/X32"
  liftSIMD coerce = getSum' @X32
"liftSIMD/getSum/X64"
  liftSIMD coerce = getSum' @X64
"liftSIMD/Product/X2"
  liftSIMD coerce = mkProduct @X2
"liftSIMD/Product/X4"
  liftSIMD coerce = mkProduct @X4
"liftSIMD/Product/X8"
  liftSIMD coerce = mkProduct @X8
"liftSIMD/Product/X16"
  liftSIMD coerce = mkProduct @X16
"liftSIMD/Product/X32"
  liftSIMD coerce = mkProduct @X32
"liftSIMD/Product/X64"
  liftSIMD coerce = mkProduct @X64
"liftSIMD/getProduct/X2"
  liftSIMD coerce = getProduct' @X2
"liftSIMD/getProduct/X4"
  liftSIMD coerce = getProduct' @X4
"liftSIMD/getProduct/X8"
  liftSIMD coerce = getProduct' @X8
"liftSIMD/getProduct/X16"
  liftSIMD coerce = getProduct' @X16
"liftSIMD/getProduct/X32"
  liftSIMD coerce = getProduct' @X32
"liftSIMD/getProduct/X64"
  liftSIMD coerce = getProduct' @X64
"liftSIMD/Min/X2"
  liftSIMD coerce = mkMin @X2
"liftSIMD/Min/X4"
  liftSIMD coerce = mkMin @X4
"liftSIMD/Min/X8"
  liftSIMD coerce = mkMin @X8
"liftSIMD/Min/X16"
  liftSIMD coerce = mkMin @X16
"liftSIMD/Min/X32"
  liftSIMD coerce = mkMin @X32
"liftSIMD/Min/X64"
  liftSIMD coerce = mkMin @X64
"liftSIMD/getMin/X2"
  liftSIMD coerce = getMin' @X2
"liftSIMD/getMin/X4"
  liftSIMD coerce = getMin' @X4
"liftSIMD/getMin/X8"
  liftSIMD coerce = getMin' @X8
"liftSIMD/getMin/X16"
  liftSIMD coerce = getMin' @X16
"liftSIMD/getMin/X32"
  liftSIMD coerce = getMin' @X32
"liftSIMD/getMin/X64"
  liftSIMD coerce = getMin' @X64
"liftSIMD/Max/X2"
  liftSIMD coerce = mkMax @X2
"liftSIMD/Max/X4"
  liftSIMD coerce = mkMax @X4
"liftSIMD/Max/X8"
  liftSIMD coerce = mkMax @X8
"liftSIMD/Max/X16"
  liftSIMD coerce = mkMax @X16
"liftSIMD/Max/X32"
  liftSIMD coerce = mkMax @X32
"liftSIMD/Max/X64"
  liftSIMD coerce = mkMax @X64
"liftSIMD/getMax/X2"
  liftSIMD coerce = getMax' @X2
"liftSIMD/getMax/X4"
  liftSIMD coerce = getMax' @X4
"liftSIMD/getMax/X8"
  liftSIMD coerce = getMax' @X8
"liftSIMD/getMax/X16"
  liftSIMD coerce = getMax' @X16
"liftSIMD/getMax/X32"
  liftSIMD coerce = getMax' @X32
"liftSIMD/getMax/X64"
  liftSIMD coerce = getMax' @X64
"liftSIMD/IEEEMin/X2"
  liftSIMD coerce = mkIEEEMin @X2
"liftSIMD/IEEEMin/X4"
  liftSIMD coerce = mkIEEEMin @X4
"liftSIMD/IEEEMin/X8"
  liftSIMD coerce = mkIEEEMin @X8
"liftSIMD/IEEEMin/X16"
  liftSIMD coerce = mkIEEEMin @X16
"liftSIMD/IEEEMin/X32"
  liftSIMD coerce = mkIEEEMin @X32
"liftSIMD/IEEEMin/X64"
  liftSIMD coerce = mkIEEEMin @X64
"liftSIMD/getIEEEMin/X2"
  liftSIMD coerce = getIEEEMin' @X2
"liftSIMD/getIEEEMin/X4"
  liftSIMD coerce = getIEEEMin' @X4
"liftSIMD/getIEEEMin/X8"
  liftSIMD coerce = getIEEEMin' @X8
"liftSIMD/getIEEEMin/X16"
  liftSIMD coerce = getIEEEMin' @X16
"liftSIMD/getIEEEMin/X32"
  liftSIMD coerce = getIEEEMin' @X32
"liftSIMD/getIEEEMin/X64"
  liftSIMD coerce = getIEEEMin' @X64
"liftSIMD/IEEEMax/X2"
  liftSIMD coerce = mkIEEEMax @X2
"liftSIMD/IEEEMax/X4"
  liftSIMD coerce = mkIEEEMax @X4
"liftSIMD/IEEEMax/X8"
  liftSIMD coerce = mkIEEEMax @X8
"liftSIMD/IEEEMax/X16"
  liftSIMD coerce = mkIEEEMax @X16
"liftSIMD/IEEEMax/X32"
  liftSIMD coerce = mkIEEEMax @X32
"liftSIMD/IEEEMax/X64"
  liftSIMD coerce = mkIEEEMax @X64
"liftSIMD/getIEEEMax/X2"
  liftSIMD coerce = getIEEEMax' @X2
"liftSIMD/getIEEEMax/X4"
  liftSIMD coerce = getIEEEMax' @X4
"liftSIMD/getIEEEMax/X8"
  liftSIMD coerce = getIEEEMax' @X8
"liftSIMD/getIEEEMax/X16"
  liftSIMD coerce = getIEEEMax' @X16
"liftSIMD/getIEEEMax/X32"
  liftSIMD coerce = getIEEEMax' @X32
"liftSIMD/getIEEEMax/X64"
  liftSIMD coerce = getIEEEMax' @X64
"liftSIMD/MinimumNumber/X2"
  liftSIMD coerce = mkMinimumNumber @X2
"liftSIMD/MinimumNumber/X4"
  liftSIMD coerce = mkMinimumNumber @X4
"liftSIMD/MinimumNumber/X8"
  liftSIMD coerce = mkMinimumNumber @X8
"liftSIMD/MinimumNumber/X16"
  liftSIMD coerce = mkMinimumNumber @X16
"liftSIMD/MinimumNumber/X32"
  liftSIMD coerce = mkMinimumNumber @X32
"liftSIMD/MinimumNumber/X64"
  liftSIMD coerce = mkMinimumNumber @X64
"liftSIMD/getMinimumNumber/X2"
  liftSIMD coerce = getMinimumNumber' @X2
"liftSIMD/getMinimumNumber/X4"
  liftSIMD coerce = getMinimumNumber' @X4
"liftSIMD/getMinimumNumber/X8"
  liftSIMD coerce = getMinimumNumber' @X8
"liftSIMD/getMinimumNumber/X16"
  liftSIMD coerce = getMinimumNumber' @X16
"liftSIMD/getMinimumNumber/X32"
  liftSIMD coerce = getMinimumNumber' @X32
"liftSIMD/getMinimumNumber/X64"
  liftSIMD coerce = getMinimumNumber' @X64
"liftSIMD/MaximumNumber/X2"
  liftSIMD coerce = mkMaximumNumber @X2
"liftSIMD/MaximumNumber/X4"
  liftSIMD coerce = mkMaximumNumber @X4
"liftSIMD/MaximumNumber/X8"
  liftSIMD coerce = mkMaximumNumber @X8
"liftSIMD/MaximumNumber/X16"
  liftSIMD coerce = mkMaximumNumber @X16
"liftSIMD/MaximumNumber/X32"
  liftSIMD coerce = mkMaximumNumber @X32
"liftSIMD/MaximumNumber/X64"
  liftSIMD coerce = mkMaximumNumber @X64
"liftSIMD/getMaximumNumber/X2"
  liftSIMD coerce = getMaximumNumber' @X2
"liftSIMD/getMaximumNumber/X4"
  liftSIMD coerce = getMaximumNumber' @X4
"liftSIMD/getMaximumNumber/X8"
  liftSIMD coerce = getMaximumNumber' @X8
"liftSIMD/getMaximumNumber/X16"
  liftSIMD coerce = getMaximumNumber' @X16
"liftSIMD/getMaximumNumber/X32"
  liftSIMD coerce = getMaximumNumber' @X32
"liftSIMD/getMaximumNumber/X64"
  liftSIMD coerce = getMaximumNumber' @X64
"liftSIMD/All/X2"
  liftSIMD coerce = mkAll @X2
"liftSIMD/All/X4"
  liftSIMD coerce = mkAll @X4
"liftSIMD/All/X8"
  liftSIMD coerce = mkAll @X8
"liftSIMD/All/X16"
  liftSIMD coerce = mkAll @X16
"liftSIMD/All/X32"
  liftSIMD coerce = mkAll @X32
"liftSIMD/All/X64"
  liftSIMD coerce = mkAll @X64
"liftSIMD/getAll/X2"
  liftSIMD coerce = getAll' @X2
"liftSIMD/getAll/X4"
  liftSIMD coerce = getAll' @X4
"liftSIMD/getAll/X8"
  liftSIMD coerce = getAll' @X8
"liftSIMD/getAll/X16"
  liftSIMD coerce = getAll' @X16
"liftSIMD/getAll/X32"
  liftSIMD coerce = getAll' @X32
"liftSIMD/getAll/X64"
  liftSIMD coerce = getAll' @X64
"liftSIMD/Any/X2"
  liftSIMD coerce = mkAny @X2
"liftSIMD/Any/X4"
  liftSIMD coerce = mkAny @X4
"liftSIMD/Any/X8"
  liftSIMD coerce = mkAny @X8
"liftSIMD/Any/X16"
  liftSIMD coerce = mkAny @X16
"liftSIMD/Any/X32"
  liftSIMD coerce = mkAny @X32
"liftSIMD/Any/X64"
  liftSIMD coerce = mkAny @X64
"liftSIMD/getAny/X2"
  liftSIMD coerce = getAny' @X2
"liftSIMD/getAny/X4"
  liftSIMD coerce = getAny' @X4
"liftSIMD/getAny/X8"
  liftSIMD coerce = getAny' @X8
"liftSIMD/getAny/X16"
  liftSIMD coerce = getAny' @X16
"liftSIMD/getAny/X32"
  liftSIMD coerce = getAny' @X32
"liftSIMD/getAny/X64"
  liftSIMD coerce = getAny' @X64
"liftSIMD2/Complex/X2"
  liftSIMD2 (:+) = mkComplex @X2
"liftSIMD2/Complex/X4"
  liftSIMD2 (:+) = mkComplex @X4
"liftSIMD2/Complex/X8"
  liftSIMD2 (:+) = mkComplex @X8
"liftSIMD2/Complex/X16"
  liftSIMD2 (:+) = mkComplex @X16
"liftSIMD2/Complex/X32"
  liftSIMD2 (:+) = mkComplex @X32
"liftSIMD2/Complex/X64"
  liftSIMD2 (:+) = mkComplex @X64
"liftSIMD2/(,)/X2"
  liftSIMD2 (,) = mkTuple2 @X2
"liftSIMD2/(,)/X4"
  liftSIMD2 (,) = mkTuple2 @X4
"liftSIMD2/(,)/X8"
  liftSIMD2 (,) = mkTuple2 @X8
"liftSIMD2/(,)/X16"
  liftSIMD2 (,) = mkTuple2 @X16
"liftSIMD2/(,)/X32"
  liftSIMD2 (,) = mkTuple2 @X32
"liftSIMD2/(,)/X64"
  liftSIMD2 (,) = mkTuple2 @X64
  #-}
