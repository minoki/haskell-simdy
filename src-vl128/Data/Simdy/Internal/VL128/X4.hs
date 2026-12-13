-- This file was created by script/Gen.hs. Do not edit by hand!
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ExtendedLiterals #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_HADDOCK hide #-}
module Data.Simdy.Internal.VL128.X4 where
import           Data.Bits
import           Data.Coerce (coerce)
import           Data.Complex
import           Data.Default (Default (def))
import           Data.Maybe (isJust, fromMaybe)
import           Data.Monoid
import           Data.Semigroup
import qualified Data.Simdy.Fusible as F
import           Data.Simdy.Internal.Bits (Boolean, BitShift)
import qualified Data.Simdy.Internal.Bits as B
import           Data.Simdy.Internal.Class
import           Data.Simdy.Internal.Shuffle
import           Data.Type.Ord (type (<))
import           Data.Simdy.Internal.VL128.Prim
import           Data.Simdy.Internal.VL128.PrimExtra
import qualified GHC.Exts
import           GHC.Exts (Ptr (..), Float (..), Double (..), coerce, (+#), IsList (..), Word8#, Word16#, Word32#, Word64#)
import           GHC.Int
import           GHC.IO
import           GHC.TypeError (Unsatisfiable, ErrorMessage (Text))
import           GHC.Word
import           Prelude hiding (not, (&&), (||), (==), (<), (<=), (>), (>=), min, max)
import qualified Prelude
-- | @'X4' a@ is a fixed-length vector of length 4.
--
-- Conceptually, @data 'X4' a = 'MkX4' !a !a !a !a@.
--
-- You can access the elements by 'mkX4', 'packX4' and 'unpackX4'.
data family X4 a
instance KnownSIMDLength X4 where
  type SIMDLength X4 = 4
  simdLength = 4
  {-# INLINE simdLength #-}
newtype instance X4 Bool = MkBoolX4 Word8
type instance Mask (X4 a) = X4 Bool
instance MaskIsLiftedBool X4 a
instance Boolean (X4 Bool) where
  (MkBoolX4 x) .&. (MkBoolX4 y) = MkBoolX4 (x .&. y)
  (MkBoolX4 x) .|. (MkBoolX4 y) = MkBoolX4 (x .|. y)
  xor (MkBoolX4 x) (MkBoolX4 y) = MkBoolX4 (xor x y)
  complement (MkBoolX4 x) = MkBoolX4 (0xf - x)
deriving via WrappedMulti X4 a instance EquatableF X4 a => Equatable (X4 a)
deriving via WrappedMulti X4 a instance OrderedF X4 a => Ordered (X4 a)
instance PackX4 X4 a => IsList (X4 a) where
  type Item (X4 a) = a
  toList = toListX4
  fromList = fromListX4
  {-# INLINE toList #-}
  {-# INLINE fromList #-}
instance PackX4 X4 Bool where
  mkX4 !x0 !x1 !x2 !x3 = MkBoolX4 ((if x0 then 0x1 else 0) .|. (if x1 then 0x2 else 0) .|. (if x2 then 0x4 else 0) .|. (if x3 then 0x8 else 0))
  unpackX4 (MkBoolX4 !x) = (testBit x 0, testBit x 1, testBit x 2, testBit x 3)
instance Broadcast X4 Bool where
  broadcast False = MkBoolX4 0
  broadcast True = MkBoolX4 0xf
  {-# INLINE broadcast #-}
instance SelectableF X4 Bool where
  selectF (MkBoolX4 !cond) (MkBoolX4 !x) (MkBoolX4 !y) = MkBoolX4 ((cond .&. x) .|. (complement cond .&. y))
  {-# INLINE selectF #-}
instance BooleanReduction X4 where
  horizontalAndBool (MkBoolX4 !cond) = cond Prelude.== 0xf
  horizontalOrBool (MkBoolX4 !cond) = cond Prelude./= 0
  {-# INLINE horizontalAndBool #-}
  {-# INLINE horizontalOrBool #-}
instance PackMask X4 where
  maskToNatural (MkBoolX4 x) = fromIntegral x
  maskFromNatural x = MkBoolX4 (fromIntegral x .&. 0xf)
  maskToInteger (MkBoolX4 x) = toInteger x
  maskFromInteger x = MkBoolX4 (fromInteger x .&. 0xf)
  {-# INLINE maskToNatural #-}
  {-# INLINE maskFromNatural #-}
  {-# INLINE maskToInteger #-}
  {-# INLINE maskFromInteger #-}
instance EquatableF X4 Bool where
  eqF (MkBoolX4 x) (MkBoolX4 y) = MkBoolX4 (0xf - xor x y)
  neF (MkBoolX4 x) (MkBoolX4 y) = MkBoolX4 (x `xor` y)
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance PackMask8 X4 where
  maskToWord8 = coerce
  maskFromWord8 x = MkBoolX4 (x .&. 0xf)
  {-# INLINE maskToWord8 #-}
  {-# INLINE maskFromWord8 #-}
instance (AllLessThan indices 4, ShuffleMany Word8# indices) => UnaryShuffleT indices X4 Bool where
  unaryShuffle (MkBoolX4 (W8# x)) = MkBoolX4 (W8# (shuffleMany# @_ @_ @indices (\_ -> x)))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 8, ShuffleMany Word8# indices) => BinaryShuffleT indices X4 Bool where
  binaryShuffle (MkBoolX4 (W8# x0)) (MkBoolX4 (W8# x1)) = MkBoolX4 (W8# (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 })))
  {-# INLINE binaryShuffle #-}
data instance X4 Float = MkFloatX4 FloatX4#
instance PackX4 X4 Float where
  mkX4 (F# x0) (F# x1) (F# x2) (F# x3) = MkFloatX4 (packFloatX4# (# x0, x1, x2, x3 #))
  unpackX4 (MkFloatX4 v0) = case unpackFloatX4# v0 of (# x0, x1, x2, x3 #) -> (F# x0, F# x1, F# x2, F# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Float where
  broadcast (F# x) = MkFloatX4 (broadcastFloatX4# x)
  {-# INLINE broadcast #-}
instance SelectableF X4 Float where
  selectF (MkBoolX4 !cond) (MkFloatX4 x0) (MkFloatX4 y0) = MkFloatX4 (selectFloatX4# cond x0 y0)
  {-# INLINE selectF #-}
instance (AllLessThan indices 4, ShuffleMany FloatX4# indices) => UnaryShuffleT indices X4 Float where
  unaryShuffle (MkFloatX4 x) = MkFloatX4 (shuffleMany# @_ @_ @indices (\_ -> x))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 8, ShuffleMany FloatX4# indices) => BinaryShuffleT indices X4 Float where
  binaryShuffle (MkFloatX4 x0) (MkFloatX4 x1) = MkFloatX4 (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 }))
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Float where
  eqF (MkFloatX4 u0) (MkFloatX4 v0) = MkBoolX4 $ (fromIntegral (eqFloatX4# u0 v0))
  {-# INLINE eqF #-}
instance OrderedF X4 Float where
  ltF (MkFloatX4 u0) (MkFloatX4 v0) = MkBoolX4 $ (fromIntegral (ltFloatX4# u0 v0))
  leF (MkFloatX4 u0) (MkFloatX4 v0) = MkBoolX4 $ (fromIntegral (leFloatX4# u0 v0))
  gtF (MkFloatX4 u0) (MkFloatX4 v0) = MkBoolX4 $ (fromIntegral (gtFloatX4# u0 v0))
  geF (MkFloatX4 u0) (MkFloatX4 v0) = MkBoolX4 $ (fromIntegral (geFloatX4# u0 v0))
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Float) where
  type MinMaxIsCompatibleWithOrd (X4 Float) = Unsatisfiable (Text "This instance is not compatible with the min/max functions in Ord")
  min (MkFloatX4 u0) (MkFloatX4 v0) = MkFloatX4 (minimumFloatX4# u0 v0)
  max (MkFloatX4 u0) (MkFloatX4 v0) = MkFloatX4 (maximumFloatX4# u0 v0)
  minimumNumber (MkFloatX4 u0) (MkFloatX4 v0) = MkFloatX4 (minimumNumberFloatX4# u0 v0)
  maximumNumber (MkFloatX4 u0) (MkFloatX4 v0) = MkFloatX4 (maximumNumberFloatX4# u0 v0)
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
-- | Lane-wise negation of @X4 Float@.
-- This is a monomorphic function (rather than a class method) so that
-- rewrite rules can turn negated products into fused multiply-add operations.
negateX4Float :: X4 Float -> X4 Float
negateX4Float (MkFloatX4 u0) = MkFloatX4 (negateFloatX4# u0)
#if defined(USE_FMA)
{-# INLINE [0] negateX4Float #-}
#else
{-# INLINE negateX4Float #-}
#endif
instance NumF X4 Float where
  plusF (MkFloatX4 u0) (MkFloatX4 v0) = MkFloatX4 (plusFloatX4# u0 v0)
  minusF (MkFloatX4 u0) (MkFloatX4 v0) = MkFloatX4 (minusFloatX4# u0 v0)
  timesF (MkFloatX4 u0) (MkFloatX4 v0) = MkFloatX4 (timesFloatX4# u0 v0)
  negateF = negateX4Float
  absF (MkFloatX4 u0) = MkFloatX4 (absFloatX4# u0)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance FractionalF X4 Float where
  divideF (MkFloatX4 u0) (MkFloatX4 v0) = MkFloatX4 (divideFloatX4# u0 v0)
  {-# INLINE divideF #-}
instance FloatingF X4 Float where
  sqrtF (MkFloatX4 u0) = MkFloatX4 (sqrtFloatX4# u0)
  {-# INLINE sqrtF #-}
instance HasFMA => FusedMultiplyAdd (X4 Float) where
#if defined(USE_FMA)
  fusedMultiplyAdd (MkFloatX4 u0) (MkFloatX4 v0) (MkFloatX4 w0) = MkFloatX4 (fmaddFloatX4# u0 v0 w0)
  {-# INLINE fusedMultiplyAdd #-}
#else
  fusedMultiplyAdd _ _ _ = fmaIsDisabled
#endif
#if defined(USE_FMA)
{-# RULES
"Fusible/*+/X4 Float" forall a b c.
  a F.* b F.+ c = fusedMultiplyAdd a b c :: X4 Float
"Fusible/*-/X4 Float" forall a b c.
  a F.* b F.- c = fusedMultiplyAdd a b (negateX4Float c) :: X4 Float
"Fusible/-*+/X4 Float" forall a b c.
  negateX4Float (a F.* b) F.+ c = fusedMultiplyAdd (negateX4Float a) b c :: X4 Float
"Fusible/-*-/X4 Float" forall a b c.
  negateX4Float (a F.* b) F.- c = fusedMultiplyAdd (negateX4Float a) b (negateX4Float c) :: X4 Float
"Fusible/+*/X4 Float" forall a b c.
  a F.+ b F.* c = fusedMultiplyAdd b c a :: X4 Float
"Fusible/-*/X4 Float" forall a b c.
  a F.- b F.* c = fusedMultiplyAdd (negateX4Float b) c a :: X4 Float
  #-}
#endif
instance EnumFromZero_ X4 Float where
  enumFromZero = MkFloatX4 (packFloatX4# (# 0.0#, 1.0#, 2.0#, 3.0# #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Float where
  indexByteArraySIMD# ba i = MkFloatX4 (indexFloatArrayAsFloatX4# ba i)
  readByteArraySIMD# mba i s0 = case readFloatArrayAsFloatX4# mba i s0 of (# s1, v0 #) -> (# s1, MkFloatX4 v0 #)
  writeByteArraySIMD# mba i (MkFloatX4 v0) s0 = writeFloatArrayAsFloatX4# mba i v0 s0
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Float where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readFloatOffAddrAsFloatX4# addr i s0 of (# s1, v0 #) -> (# s1, MkFloatX4 v0 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkFloatX4 v0) = IO (\s0 -> case writeFloatOffAddrAsFloatX4# addr i v0 s0 of s1 -> (# s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Double = MkDoubleX4WithVec128 DoubleX2# DoubleX2#
instance PackX4 X4 Double where
  mkX4 (D# x0) (D# x1) (D# x2) (D# x3) = MkDoubleX4WithVec128 (packDoubleX2# (# x0, x1 #)) (packDoubleX2# (# x2, x3 #))
  unpackX4 (MkDoubleX4WithVec128 v0 v1) = case unpackDoubleX2# v0 of (# x0, x1 #) -> case unpackDoubleX2# v1 of (# x2, x3 #) -> (D# x0, D# x1, D# x2, D# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Double where
  broadcast (D# x) = let !v = broadcastDoubleX2# x in MkDoubleX4WithVec128 v v
  {-# INLINE broadcast #-}
instance SelectableF X4 Double where
  selectF (MkBoolX4 !cond) (MkDoubleX4WithVec128 x0 x1) (MkDoubleX4WithVec128 y0 y1) = MkDoubleX4WithVec128 (selectDoubleX2# (cond `unsafeShiftR` 0) x0 y0) (selectDoubleX2# (cond `unsafeShiftR` 2) x1 y1)
  {-# INLINE selectF #-}
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, ShuffleMany DoubleX2# [i0, i1], ShuffleMany DoubleX2# [i2, i3]) => UnaryShuffleT [i0, i1, i2, i3] X4 Double where
  unaryShuffle (MkDoubleX4WithVec128 x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkDoubleX4WithVec128 (shuffleMany# @_ @_ @[i0, i1] sources) (shuffleMany# @_ @_ @[i2, i3] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, ShuffleMany DoubleX2# [i0, i1], ShuffleMany DoubleX2# [i2, i3]) => BinaryShuffleT [i0, i1, i2, i3] X4 Double where
  binaryShuffle (MkDoubleX4WithVec128 x0 x1) (MkDoubleX4WithVec128 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkDoubleX4WithVec128 (shuffleMany# @_ @_ @[i0, i1] sources) (shuffleMany# @_ @_ @[i2, i3] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Double where
  eqF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (eqDoubleX2# u0 v0)) .|. (fromIntegral (eqDoubleX2# u1 v1) `unsafeShiftL` 2)
  {-# INLINE eqF #-}
instance OrderedF X4 Double where
  ltF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (ltDoubleX2# u0 v0)) .|. (fromIntegral (ltDoubleX2# u1 v1) `unsafeShiftL` 2)
  leF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (leDoubleX2# u0 v0)) .|. (fromIntegral (leDoubleX2# u1 v1) `unsafeShiftL` 2)
  gtF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (gtDoubleX2# u0 v0)) .|. (fromIntegral (gtDoubleX2# u1 v1) `unsafeShiftL` 2)
  geF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (geDoubleX2# u0 v0)) .|. (fromIntegral (geDoubleX2# u1 v1) `unsafeShiftL` 2)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Double) where
  type MinMaxIsCompatibleWithOrd (X4 Double) = Unsatisfiable (Text "This instance is not compatible with the min/max functions in Ord")
  min (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkDoubleX4WithVec128 (minimumDoubleX2# u0 v0) (minimumDoubleX2# u1 v1)
  max (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkDoubleX4WithVec128 (maximumDoubleX2# u0 v0) (maximumDoubleX2# u1 v1)
  minimumNumber (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkDoubleX4WithVec128 (minimumNumberDoubleX2# u0 v0) (minimumNumberDoubleX2# u1 v1)
  maximumNumber (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkDoubleX4WithVec128 (maximumNumberDoubleX2# u0 v0) (maximumNumberDoubleX2# u1 v1)
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
-- | Lane-wise negation of @X4 Double@.
-- This is a monomorphic function (rather than a class method) so that
-- rewrite rules can turn negated products into fused multiply-add operations.
negateX4Double :: X4 Double -> X4 Double
negateX4Double (MkDoubleX4WithVec128 u0 u1) = MkDoubleX4WithVec128 (negateDoubleX2# u0) (negateDoubleX2# u1)
#if defined(USE_FMA)
{-# INLINE [0] negateX4Double #-}
#else
{-# INLINE negateX4Double #-}
#endif
instance NumF X4 Double where
  plusF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkDoubleX4WithVec128 (plusDoubleX2# u0 v0) (plusDoubleX2# u1 v1)
  minusF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkDoubleX4WithVec128 (minusDoubleX2# u0 v0) (minusDoubleX2# u1 v1)
  timesF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkDoubleX4WithVec128 (timesDoubleX2# u0 v0) (timesDoubleX2# u1 v1)
  negateF = negateX4Double
  absF (MkDoubleX4WithVec128 u0 u1) = MkDoubleX4WithVec128 (absDoubleX2# u0) (absDoubleX2# u1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance FractionalF X4 Double where
  divideF (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) = MkDoubleX4WithVec128 (divideDoubleX2# u0 v0) (divideDoubleX2# u1 v1)
  {-# INLINE divideF #-}
instance FloatingF X4 Double where
  sqrtF (MkDoubleX4WithVec128 u0 u1) = MkDoubleX4WithVec128 (sqrtDoubleX2# u0) (sqrtDoubleX2# u1)
  {-# INLINE sqrtF #-}
instance HasFMA => FusedMultiplyAdd (X4 Double) where
#if defined(USE_FMA)
  fusedMultiplyAdd (MkDoubleX4WithVec128 u0 u1) (MkDoubleX4WithVec128 v0 v1) (MkDoubleX4WithVec128 w0 w1) = MkDoubleX4WithVec128 (fmaddDoubleX2# u0 v0 w0) (fmaddDoubleX2# u1 v1 w1)
  {-# INLINE fusedMultiplyAdd #-}
#else
  fusedMultiplyAdd _ _ _ = fmaIsDisabled
#endif
#if defined(USE_FMA)
{-# RULES
"Fusible/*+/X4 Double" forall a b c.
  a F.* b F.+ c = fusedMultiplyAdd a b c :: X4 Double
"Fusible/*-/X4 Double" forall a b c.
  a F.* b F.- c = fusedMultiplyAdd a b (negateX4Double c) :: X4 Double
"Fusible/-*+/X4 Double" forall a b c.
  negateX4Double (a F.* b) F.+ c = fusedMultiplyAdd (negateX4Double a) b c :: X4 Double
"Fusible/-*-/X4 Double" forall a b c.
  negateX4Double (a F.* b) F.- c = fusedMultiplyAdd (negateX4Double a) b (negateX4Double c) :: X4 Double
"Fusible/+*/X4 Double" forall a b c.
  a F.+ b F.* c = fusedMultiplyAdd b c a :: X4 Double
"Fusible/-*/X4 Double" forall a b c.
  a F.- b F.* c = fusedMultiplyAdd (negateX4Double b) c a :: X4 Double
  #-}
#endif
instance EnumFromZero_ X4 Double where
  enumFromZero = MkDoubleX4WithVec128 (packDoubleX2# (# 0.0##, 1.0## #)) (packDoubleX2# (# 2.0##, 3.0## #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Double where
  indexByteArraySIMD# ba i = MkDoubleX4WithVec128 (indexDoubleArrayAsDoubleX2# ba i) (indexDoubleArrayAsDoubleX2# ba (i +# 2#))
  readByteArraySIMD# mba i s0 = case readDoubleArrayAsDoubleX2# mba i s0 of (# s1, v0 #) -> case readDoubleArrayAsDoubleX2# mba (i +# 2#) s1 of (# s2, v1 #) -> (# s2, MkDoubleX4WithVec128 v0 v1 #)
  writeByteArraySIMD# mba i (MkDoubleX4WithVec128 v0 v1) s0 = case writeDoubleArrayAsDoubleX2# mba i v0 s0 of s1 -> writeDoubleArrayAsDoubleX2# mba (i +# 2#) v1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Double where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readDoubleOffAddrAsDoubleX2# addr i s0 of (# s1, v0 #) -> case readDoubleOffAddrAsDoubleX2# addr (i +# 2#) s1 of (# s2, v1 #) -> (# s2, MkDoubleX4WithVec128 v0 v1 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkDoubleX4WithVec128 v0 v1) = IO (\s0 -> case writeDoubleOffAddrAsDoubleX2# addr i v0 s0 of s1 -> case writeDoubleOffAddrAsDoubleX2# addr (i +# 2#) v1 s1 of s2 -> (# s2, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
#if MIN_VERSION_GLASGOW_HASKELL(9, 14, 0, 0) || defined(__GLASGOW_HASKELL_LLVM__)
instance ImplementationDescription X4 where
  implementationDescription _ = "X4;maxBits=128"
data instance X4 Int8 = MkInt8X4 Int8X16#
instance PackX4 X4 Int8 where
  mkX4 (I8# x0) (I8# x1) (I8# x2) (I8# x3) = MkInt8X4 (packInt8X16# (# x0, x1, x2, x3, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8 #))
  unpackX4 (MkInt8X4 v0) = case unpackInt8X16# v0 of (# x0, x1, x2, x3, _, _, _, _, _, _, _, _, _, _, _, _ #) -> (I8# x0, I8# x1, I8# x2, I8# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Int8 where
  broadcast (I8# x) = MkInt8X4 (broadcastInt8X16# x)
  {-# INLINE broadcast #-}
instance SelectableF X4 Int8 where
  selectF (MkBoolX4 !cond) (MkInt8X4 x0) (MkInt8X4 y0) = MkInt8X4 (selectInt8X16# (fromIntegral cond) x0 y0)
  {-# INLINE selectF #-}
instance (AllLessThan indices 4, ShuffleMany Int8X16# indices) => UnaryShuffleT indices X4 Int8 where
  unaryShuffle (MkInt8X4 x) = MkInt8X4 (shuffleMany# @_ @_ @indices (\_ -> x))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 8, ShuffleMany Int8X16# indices) => BinaryShuffleT indices X4 Int8 where
  binaryShuffle (MkInt8X4 x0) (MkInt8X4 x1) = MkInt8X4 (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 }))
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Int8 where
  eqF (MkInt8X4 u0) (MkInt8X4 v0) = MkBoolX4 $ (fromIntegral (eqInt8X16# u0 v0 .&. 0xf))
  {-# INLINE eqF #-}
instance OrderedF X4 Int8 where
  ltF (MkInt8X4 u0) (MkInt8X4 v0) = MkBoolX4 $ (fromIntegral (ltInt8X16# u0 v0 .&. 0xf))
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Int8) where
  type MinMaxIsCompatibleWithOrd (X4 Int8) = ()
  min (MkInt8X4 u0) (MkInt8X4 v0) = MkInt8X4 (minInt8X16# u0 v0)
  max (MkInt8X4 u0) (MkInt8X4 v0) = MkInt8X4 (maxInt8X16# u0 v0)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Int8 where
  plusF (MkInt8X4 u0) (MkInt8X4 v0) = MkInt8X4 (plusInt8X16# u0 v0)
  minusF (MkInt8X4 u0) (MkInt8X4 v0) = MkInt8X4 (minusInt8X16# u0 v0)
  timesF (MkInt8X4 u0) (MkInt8X4 v0) = MkInt8X4 (timesInt8X16# u0 v0)
  negateF (MkInt8X4 u0) = MkInt8X4 (negateInt8X16# u0)
  absF (MkInt8X4 u0) = MkInt8X4 (absInt8X16# u0)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance Boolean (X4 Int8) where
  (MkInt8X4 u0) .&. (MkInt8X4 v0) = MkInt8X4 (andInt8X16# u0 v0)
  (MkInt8X4 u0) .|. (MkInt8X4 v0) = MkInt8X4 (orInt8X16# u0 v0)
  xor (MkInt8X4 u0) (MkInt8X4 v0) = MkInt8X4 (xorInt8X16# u0 v0)
  complement (MkInt8X4 u0) = MkInt8X4 (complementInt8X16# u0)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Int8) where
  shiftL (MkInt8X4 u0) (I# i) = MkInt8X4 (shiftLInt8X16# u0 i)
  shiftR (MkInt8X4 u0) (I# i) = MkInt8X4 (shiftRInt8X16# u0 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X4 Int8 where
  enumFromZero = MkInt8X4 (packInt8X16# (# 0#Int8, 1#Int8, 2#Int8, 3#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Int8 where
  indexByteArraySIMD# ba i = MkInt8X4 (packInt8X16# (# GHC.Exts.indexInt8Array# ba i, GHC.Exts.indexInt8Array# ba (i +# 1#), GHC.Exts.indexInt8Array# ba (i +# 2#), GHC.Exts.indexInt8Array# ba (i +# 3#), 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8 #))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt8Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt8Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt8Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt8Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt8X4 (packInt8X16# (# x0, x1, x2, x3, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8 #)) #)
  writeByteArraySIMD# mba i (MkInt8X4 v0) s0 = case unpackInt8X16# v0 of (# x0, x1, x2, x3, _, _, _, _, _, _, _, _, _, _, _, _ #) -> case GHC.Exts.writeInt8Array# mba i x0 s0 of s1 -> case GHC.Exts.writeInt8Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt8Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeInt8Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Int8 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt8OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt8OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt8OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt8OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt8X4 (packInt8X16# (# x0, x1, x2, x3, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8, 0#Int8 #)) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt8X4 v0) = IO (\s0 -> case unpackInt8X16# v0 of (# x0, x1, x2, x3, _, _, _, _, _, _, _, _, _, _, _, _ #) -> case GHC.Exts.writeInt8OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeInt8OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt8OffAddr# addr (i +# 2#) x2 s2 of s3 -> case GHC.Exts.writeInt8OffAddr# addr (i +# 3#) x3 s3 of s4 -> (# s4, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Int16 = MkInt16X4 Int16X8#
instance PackX4 X4 Int16 where
  mkX4 (I16# x0) (I16# x1) (I16# x2) (I16# x3) = MkInt16X4 (packInt16X8# (# x0, x1, x2, x3, 0#Int16, 0#Int16, 0#Int16, 0#Int16 #))
  unpackX4 (MkInt16X4 v0) = case unpackInt16X8# v0 of (# x0, x1, x2, x3, _, _, _, _ #) -> (I16# x0, I16# x1, I16# x2, I16# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Int16 where
  broadcast (I16# x) = MkInt16X4 (broadcastInt16X8# x)
  {-# INLINE broadcast #-}
instance SelectableF X4 Int16 where
  selectF (MkBoolX4 !cond) (MkInt16X4 x0) (MkInt16X4 y0) = MkInt16X4 (selectInt16X8# cond x0 y0)
  {-# INLINE selectF #-}
instance (AllLessThan indices 4, ShuffleMany Int16X8# indices) => UnaryShuffleT indices X4 Int16 where
  unaryShuffle (MkInt16X4 x) = MkInt16X4 (shuffleMany# @_ @_ @indices (\_ -> x))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 8, ShuffleMany Int16X8# indices) => BinaryShuffleT indices X4 Int16 where
  binaryShuffle (MkInt16X4 x0) (MkInt16X4 x1) = MkInt16X4 (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 }))
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Int16 where
  eqF (MkInt16X4 u0) (MkInt16X4 v0) = MkBoolX4 $ (fromIntegral (eqInt16X8# u0 v0 .&. 0xf))
  {-# INLINE eqF #-}
instance OrderedF X4 Int16 where
  ltF (MkInt16X4 u0) (MkInt16X4 v0) = MkBoolX4 $ (fromIntegral (ltInt16X8# u0 v0 .&. 0xf))
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Int16) where
  type MinMaxIsCompatibleWithOrd (X4 Int16) = ()
  min (MkInt16X4 u0) (MkInt16X4 v0) = MkInt16X4 (minInt16X8# u0 v0)
  max (MkInt16X4 u0) (MkInt16X4 v0) = MkInt16X4 (maxInt16X8# u0 v0)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Int16 where
  plusF (MkInt16X4 u0) (MkInt16X4 v0) = MkInt16X4 (plusInt16X8# u0 v0)
  minusF (MkInt16X4 u0) (MkInt16X4 v0) = MkInt16X4 (minusInt16X8# u0 v0)
  timesF (MkInt16X4 u0) (MkInt16X4 v0) = MkInt16X4 (timesInt16X8# u0 v0)
  negateF (MkInt16X4 u0) = MkInt16X4 (negateInt16X8# u0)
  absF (MkInt16X4 u0) = MkInt16X4 (absInt16X8# u0)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance Boolean (X4 Int16) where
  (MkInt16X4 u0) .&. (MkInt16X4 v0) = MkInt16X4 (andInt16X8# u0 v0)
  (MkInt16X4 u0) .|. (MkInt16X4 v0) = MkInt16X4 (orInt16X8# u0 v0)
  xor (MkInt16X4 u0) (MkInt16X4 v0) = MkInt16X4 (xorInt16X8# u0 v0)
  complement (MkInt16X4 u0) = MkInt16X4 (complementInt16X8# u0)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Int16) where
  shiftL (MkInt16X4 u0) (I# i) = MkInt16X4 (shiftLInt16X8# u0 i)
  shiftR (MkInt16X4 u0) (I# i) = MkInt16X4 (shiftRInt16X8# u0 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X4 Int16 where
  enumFromZero = MkInt16X4 (packInt16X8# (# 0#Int16, 1#Int16, 2#Int16, 3#Int16, 0#Int16, 0#Int16, 0#Int16, 0#Int16 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Int16 where
  indexByteArraySIMD# ba i = MkInt16X4 (packInt16X8# (# GHC.Exts.indexInt16Array# ba i, GHC.Exts.indexInt16Array# ba (i +# 1#), GHC.Exts.indexInt16Array# ba (i +# 2#), GHC.Exts.indexInt16Array# ba (i +# 3#), 0#Int16, 0#Int16, 0#Int16, 0#Int16 #))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt16Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt16Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt16Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt16Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt16X4 (packInt16X8# (# x0, x1, x2, x3, 0#Int16, 0#Int16, 0#Int16, 0#Int16 #)) #)
  writeByteArraySIMD# mba i (MkInt16X4 v0) s0 = case unpackInt16X8# v0 of (# x0, x1, x2, x3, _, _, _, _ #) -> case GHC.Exts.writeInt16Array# mba i x0 s0 of s1 -> case GHC.Exts.writeInt16Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt16Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeInt16Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Int16 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt16OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt16OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt16OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt16OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt16X4 (packInt16X8# (# x0, x1, x2, x3, 0#Int16, 0#Int16, 0#Int16, 0#Int16 #)) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt16X4 v0) = IO (\s0 -> case unpackInt16X8# v0 of (# x0, x1, x2, x3, _, _, _, _ #) -> case GHC.Exts.writeInt16OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeInt16OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt16OffAddr# addr (i +# 2#) x2 s2 of s3 -> case GHC.Exts.writeInt16OffAddr# addr (i +# 3#) x3 s3 of s4 -> (# s4, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Int32 = MkInt32X4 Int32X4#
instance PackX4 X4 Int32 where
  mkX4 (I32# x0) (I32# x1) (I32# x2) (I32# x3) = MkInt32X4 (packInt32X4# (# x0, x1, x2, x3 #))
  unpackX4 (MkInt32X4 v0) = case unpackInt32X4# v0 of (# x0, x1, x2, x3 #) -> (I32# x0, I32# x1, I32# x2, I32# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Int32 where
  broadcast (I32# x) = MkInt32X4 (broadcastInt32X4# x)
  {-# INLINE broadcast #-}
instance SelectableF X4 Int32 where
  selectF (MkBoolX4 !cond) (MkInt32X4 x0) (MkInt32X4 y0) = MkInt32X4 (selectInt32X4# cond x0 y0)
  {-# INLINE selectF #-}
instance (AllLessThan indices 4, ShuffleMany Int32X4# indices) => UnaryShuffleT indices X4 Int32 where
  unaryShuffle (MkInt32X4 x) = MkInt32X4 (shuffleMany# @_ @_ @indices (\_ -> x))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 8, ShuffleMany Int32X4# indices) => BinaryShuffleT indices X4 Int32 where
  binaryShuffle (MkInt32X4 x0) (MkInt32X4 x1) = MkInt32X4 (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 }))
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Int32 where
  eqF (MkInt32X4 u0) (MkInt32X4 v0) = MkBoolX4 $ (fromIntegral (eqInt32X4# u0 v0))
  {-# INLINE eqF #-}
instance OrderedF X4 Int32 where
  ltF (MkInt32X4 u0) (MkInt32X4 v0) = MkBoolX4 $ (fromIntegral (ltInt32X4# u0 v0))
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Int32) where
  type MinMaxIsCompatibleWithOrd (X4 Int32) = ()
  min (MkInt32X4 u0) (MkInt32X4 v0) = MkInt32X4 (minInt32X4# u0 v0)
  max (MkInt32X4 u0) (MkInt32X4 v0) = MkInt32X4 (maxInt32X4# u0 v0)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Int32 where
  plusF (MkInt32X4 u0) (MkInt32X4 v0) = MkInt32X4 (plusInt32X4# u0 v0)
  minusF (MkInt32X4 u0) (MkInt32X4 v0) = MkInt32X4 (minusInt32X4# u0 v0)
  timesF (MkInt32X4 u0) (MkInt32X4 v0) = MkInt32X4 (timesInt32X4# u0 v0)
  negateF (MkInt32X4 u0) = MkInt32X4 (negateInt32X4# u0)
  absF (MkInt32X4 u0) = MkInt32X4 (absInt32X4# u0)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance Boolean (X4 Int32) where
  (MkInt32X4 u0) .&. (MkInt32X4 v0) = MkInt32X4 (andInt32X4# u0 v0)
  (MkInt32X4 u0) .|. (MkInt32X4 v0) = MkInt32X4 (orInt32X4# u0 v0)
  xor (MkInt32X4 u0) (MkInt32X4 v0) = MkInt32X4 (xorInt32X4# u0 v0)
  complement (MkInt32X4 u0) = MkInt32X4 (complementInt32X4# u0)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Int32) where
  shiftL (MkInt32X4 u0) (I# i) = MkInt32X4 (shiftLInt32X4# u0 i)
  shiftR (MkInt32X4 u0) (I# i) = MkInt32X4 (shiftRInt32X4# u0 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X4 Int32 where
  enumFromZero = MkInt32X4 (packInt32X4# (# 0#Int32, 1#Int32, 2#Int32, 3#Int32 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Int32 where
  indexByteArraySIMD# ba i = MkInt32X4 (indexInt32ArrayAsInt32X4# ba i)
  readByteArraySIMD# mba i s0 = case readInt32ArrayAsInt32X4# mba i s0 of (# s1, v0 #) -> (# s1, MkInt32X4 v0 #)
  writeByteArraySIMD# mba i (MkInt32X4 v0) s0 = writeInt32ArrayAsInt32X4# mba i v0 s0
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Int32 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readInt32OffAddrAsInt32X4# addr i s0 of (# s1, v0 #) -> (# s1, MkInt32X4 v0 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt32X4 v0) = IO (\s0 -> case writeInt32OffAddrAsInt32X4# addr i v0 s0 of s1 -> (# s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Int64 = MkInt64X4WithVec128 Int64X2# Int64X2#
instance PackX4 X4 Int64 where
  mkX4 (I64# x0) (I64# x1) (I64# x2) (I64# x3) = MkInt64X4WithVec128 (packInt64X2# (# x0, x1 #)) (packInt64X2# (# x2, x3 #))
  unpackX4 (MkInt64X4WithVec128 v0 v1) = case unpackInt64X2# v0 of (# x0, x1 #) -> case unpackInt64X2# v1 of (# x2, x3 #) -> (I64# x0, I64# x1, I64# x2, I64# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Int64 where
  broadcast (I64# x) = let !v = broadcastInt64X2# x in MkInt64X4WithVec128 v v
  {-# INLINE broadcast #-}
instance SelectableF X4 Int64 where
  selectF (MkBoolX4 !cond) (MkInt64X4WithVec128 x0 x1) (MkInt64X4WithVec128 y0 y1) = MkInt64X4WithVec128 (selectInt64X2# (cond `unsafeShiftR` 0) x0 y0) (selectInt64X2# (cond `unsafeShiftR` 2) x1 y1)
  {-# INLINE selectF #-}
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, ShuffleMany Int64X2# [i0, i1], ShuffleMany Int64X2# [i2, i3]) => UnaryShuffleT [i0, i1, i2, i3] X4 Int64 where
  unaryShuffle (MkInt64X4WithVec128 x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkInt64X4WithVec128 (shuffleMany# @_ @_ @[i0, i1] sources) (shuffleMany# @_ @_ @[i2, i3] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, ShuffleMany Int64X2# [i0, i1], ShuffleMany Int64X2# [i2, i3]) => BinaryShuffleT [i0, i1, i2, i3] X4 Int64 where
  binaryShuffle (MkInt64X4WithVec128 x0 x1) (MkInt64X4WithVec128 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt64X4WithVec128 (shuffleMany# @_ @_ @[i0, i1] sources) (shuffleMany# @_ @_ @[i2, i3] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Int64 where
  eqF (MkInt64X4WithVec128 u0 u1) (MkInt64X4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (eqInt64X2# u0 v0)) .|. (fromIntegral (eqInt64X2# u1 v1) `unsafeShiftL` 2)
  {-# INLINE eqF #-}
instance OrderedF X4 Int64 where
  ltF (MkInt64X4WithVec128 u0 u1) (MkInt64X4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (ltInt64X2# u0 v0)) .|. (fromIntegral (ltInt64X2# u1 v1) `unsafeShiftL` 2)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Int64) where
  type MinMaxIsCompatibleWithOrd (X4 Int64) = ()
  min (MkInt64X4WithVec128 u0 u1) (MkInt64X4WithVec128 v0 v1) = MkInt64X4WithVec128 (minInt64X2# u0 v0) (minInt64X2# u1 v1)
  max (MkInt64X4WithVec128 u0 u1) (MkInt64X4WithVec128 v0 v1) = MkInt64X4WithVec128 (maxInt64X2# u0 v0) (maxInt64X2# u1 v1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Int64 where
  plusF (MkInt64X4WithVec128 u0 u1) (MkInt64X4WithVec128 v0 v1) = MkInt64X4WithVec128 (plusInt64X2# u0 v0) (plusInt64X2# u1 v1)
  minusF (MkInt64X4WithVec128 u0 u1) (MkInt64X4WithVec128 v0 v1) = MkInt64X4WithVec128 (minusInt64X2# u0 v0) (minusInt64X2# u1 v1)
  timesF (MkInt64X4WithVec128 u0 u1) (MkInt64X4WithVec128 v0 v1) = MkInt64X4WithVec128 (timesInt64X2# u0 v0) (timesInt64X2# u1 v1)
  negateF (MkInt64X4WithVec128 u0 u1) = MkInt64X4WithVec128 (negateInt64X2# u0) (negateInt64X2# u1)
  absF (MkInt64X4WithVec128 u0 u1) = MkInt64X4WithVec128 (absInt64X2# u0) (absInt64X2# u1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance Boolean (X4 Int64) where
  (MkInt64X4WithVec128 u0 u1) .&. (MkInt64X4WithVec128 v0 v1) = MkInt64X4WithVec128 (andInt64X2# u0 v0) (andInt64X2# u1 v1)
  (MkInt64X4WithVec128 u0 u1) .|. (MkInt64X4WithVec128 v0 v1) = MkInt64X4WithVec128 (orInt64X2# u0 v0) (orInt64X2# u1 v1)
  xor (MkInt64X4WithVec128 u0 u1) (MkInt64X4WithVec128 v0 v1) = MkInt64X4WithVec128 (xorInt64X2# u0 v0) (xorInt64X2# u1 v1)
  complement (MkInt64X4WithVec128 u0 u1) = MkInt64X4WithVec128 (complementInt64X2# u0) (complementInt64X2# u1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Int64) where
  shiftL (MkInt64X4WithVec128 u0 u1) (I# i) = MkInt64X4WithVec128 (shiftLInt64X2# u0 i) (shiftLInt64X2# u1 i)
  shiftR (MkInt64X4WithVec128 u0 u1) (I# i) = MkInt64X4WithVec128 (shiftRInt64X2# u0 i) (shiftRInt64X2# u1 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X4 Int64 where
  enumFromZero = MkInt64X4WithVec128 (packInt64X2# (# 0#Int64, 1#Int64 #)) (packInt64X2# (# 2#Int64, 3#Int64 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Int64 where
  indexByteArraySIMD# ba i = MkInt64X4WithVec128 (indexInt64ArrayAsInt64X2# ba i) (indexInt64ArrayAsInt64X2# ba (i +# 2#))
  readByteArraySIMD# mba i s0 = case readInt64ArrayAsInt64X2# mba i s0 of (# s1, v0 #) -> case readInt64ArrayAsInt64X2# mba (i +# 2#) s1 of (# s2, v1 #) -> (# s2, MkInt64X4WithVec128 v0 v1 #)
  writeByteArraySIMD# mba i (MkInt64X4WithVec128 v0 v1) s0 = case writeInt64ArrayAsInt64X2# mba i v0 s0 of s1 -> writeInt64ArrayAsInt64X2# mba (i +# 2#) v1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Int64 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readInt64OffAddrAsInt64X2# addr i s0 of (# s1, v0 #) -> case readInt64OffAddrAsInt64X2# addr (i +# 2#) s1 of (# s2, v1 #) -> (# s2, MkInt64X4WithVec128 v0 v1 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt64X4WithVec128 v0 v1) = IO (\s0 -> case writeInt64OffAddrAsInt64X2# addr i v0 s0 of s1 -> case writeInt64OffAddrAsInt64X2# addr (i +# 2#) v1 s1 of s2 -> (# s2, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Word8 = MkWord8X4 Word8X16#
instance PackX4 X4 Word8 where
  mkX4 (W8# x0) (W8# x1) (W8# x2) (W8# x3) = MkWord8X4 (packWord8X16# (# x0, x1, x2, x3, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8 #))
  unpackX4 (MkWord8X4 v0) = case unpackWord8X16# v0 of (# x0, x1, x2, x3, _, _, _, _, _, _, _, _, _, _, _, _ #) -> (W8# x0, W8# x1, W8# x2, W8# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Word8 where
  broadcast (W8# x) = MkWord8X4 (broadcastWord8X16# x)
  {-# INLINE broadcast #-}
instance SelectableF X4 Word8 where
  selectF (MkBoolX4 !cond) (MkWord8X4 x0) (MkWord8X4 y0) = MkWord8X4 (selectWord8X16# (fromIntegral cond) x0 y0)
  {-# INLINE selectF #-}
instance (AllLessThan indices 4, ShuffleMany Word8X16# indices) => UnaryShuffleT indices X4 Word8 where
  unaryShuffle (MkWord8X4 x) = MkWord8X4 (shuffleMany# @_ @_ @indices (\_ -> x))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 8, ShuffleMany Word8X16# indices) => BinaryShuffleT indices X4 Word8 where
  binaryShuffle (MkWord8X4 x0) (MkWord8X4 x1) = MkWord8X4 (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 }))
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Word8 where
  eqF (MkWord8X4 u0) (MkWord8X4 v0) = MkBoolX4 $ (fromIntegral (eqWord8X16# u0 v0 .&. 0xf))
  {-# INLINE eqF #-}
instance OrderedF X4 Word8 where
  ltF (MkWord8X4 u0) (MkWord8X4 v0) = MkBoolX4 $ (fromIntegral (ltWord8X16# u0 v0 .&. 0xf))
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Word8) where
  type MinMaxIsCompatibleWithOrd (X4 Word8) = ()
  min (MkWord8X4 u0) (MkWord8X4 v0) = MkWord8X4 (minWord8X16# u0 v0)
  max (MkWord8X4 u0) (MkWord8X4 v0) = MkWord8X4 (maxWord8X16# u0 v0)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Word8 where
  plusF (MkWord8X4 u0) (MkWord8X4 v0) = MkWord8X4 (plusWord8X16# u0 v0)
  minusF (MkWord8X4 u0) (MkWord8X4 v0) = MkWord8X4 (minusWord8X16# u0 v0)
  timesF (MkWord8X4 u0) (MkWord8X4 v0) = MkWord8X4 (timesWord8X16# u0 v0)
  -- Currently, there is no negateWord8X16#
  absF x = x
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE absF #-}
instance Boolean (X4 Word8) where
  (MkWord8X4 u0) .&. (MkWord8X4 v0) = MkWord8X4 (andWord8X16# u0 v0)
  (MkWord8X4 u0) .|. (MkWord8X4 v0) = MkWord8X4 (orWord8X16# u0 v0)
  xor (MkWord8X4 u0) (MkWord8X4 v0) = MkWord8X4 (xorWord8X16# u0 v0)
  complement (MkWord8X4 u0) = MkWord8X4 (complementWord8X16# u0)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Word8) where
  shiftL (MkWord8X4 u0) (I# i) = MkWord8X4 (shiftLWord8X16# u0 i)
  shiftR (MkWord8X4 u0) (I# i) = MkWord8X4 (shiftRWord8X16# u0 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X4 Word8 where
  enumFromZero = MkWord8X4 (packWord8X16# (# 0#Word8, 1#Word8, 2#Word8, 3#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Word8 where
  indexByteArraySIMD# ba i = MkWord8X4 (packWord8X16# (# GHC.Exts.indexWord8Array# ba i, GHC.Exts.indexWord8Array# ba (i +# 1#), GHC.Exts.indexWord8Array# ba (i +# 2#), GHC.Exts.indexWord8Array# ba (i +# 3#), 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8 #))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord8Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord8Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord8Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord8Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord8X4 (packWord8X16# (# x0, x1, x2, x3, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8 #)) #)
  writeByteArraySIMD# mba i (MkWord8X4 v0) s0 = case unpackWord8X16# v0 of (# x0, x1, x2, x3, _, _, _, _, _, _, _, _, _, _, _, _ #) -> case GHC.Exts.writeWord8Array# mba i x0 s0 of s1 -> case GHC.Exts.writeWord8Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord8Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeWord8Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Word8 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord8OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord8OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord8OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord8OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord8X4 (packWord8X16# (# x0, x1, x2, x3, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8, 0#Word8 #)) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord8X4 v0) = IO (\s0 -> case unpackWord8X16# v0 of (# x0, x1, x2, x3, _, _, _, _, _, _, _, _, _, _, _, _ #) -> case GHC.Exts.writeWord8OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeWord8OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord8OffAddr# addr (i +# 2#) x2 s2 of s3 -> case GHC.Exts.writeWord8OffAddr# addr (i +# 3#) x3 s3 of s4 -> (# s4, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Word16 = MkWord16X4 Word16X8#
instance PackX4 X4 Word16 where
  mkX4 (W16# x0) (W16# x1) (W16# x2) (W16# x3) = MkWord16X4 (packWord16X8# (# x0, x1, x2, x3, 0#Word16, 0#Word16, 0#Word16, 0#Word16 #))
  unpackX4 (MkWord16X4 v0) = case unpackWord16X8# v0 of (# x0, x1, x2, x3, _, _, _, _ #) -> (W16# x0, W16# x1, W16# x2, W16# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Word16 where
  broadcast (W16# x) = MkWord16X4 (broadcastWord16X8# x)
  {-# INLINE broadcast #-}
instance SelectableF X4 Word16 where
  selectF (MkBoolX4 !cond) (MkWord16X4 x0) (MkWord16X4 y0) = MkWord16X4 (selectWord16X8# cond x0 y0)
  {-# INLINE selectF #-}
instance (AllLessThan indices 4, ShuffleMany Word16X8# indices) => UnaryShuffleT indices X4 Word16 where
  unaryShuffle (MkWord16X4 x) = MkWord16X4 (shuffleMany# @_ @_ @indices (\_ -> x))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 8, ShuffleMany Word16X8# indices) => BinaryShuffleT indices X4 Word16 where
  binaryShuffle (MkWord16X4 x0) (MkWord16X4 x1) = MkWord16X4 (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 }))
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Word16 where
  eqF (MkWord16X4 u0) (MkWord16X4 v0) = MkBoolX4 $ (fromIntegral (eqWord16X8# u0 v0 .&. 0xf))
  {-# INLINE eqF #-}
instance OrderedF X4 Word16 where
  ltF (MkWord16X4 u0) (MkWord16X4 v0) = MkBoolX4 $ (fromIntegral (ltWord16X8# u0 v0 .&. 0xf))
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Word16) where
  type MinMaxIsCompatibleWithOrd (X4 Word16) = ()
  min (MkWord16X4 u0) (MkWord16X4 v0) = MkWord16X4 (minWord16X8# u0 v0)
  max (MkWord16X4 u0) (MkWord16X4 v0) = MkWord16X4 (maxWord16X8# u0 v0)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Word16 where
  plusF (MkWord16X4 u0) (MkWord16X4 v0) = MkWord16X4 (plusWord16X8# u0 v0)
  minusF (MkWord16X4 u0) (MkWord16X4 v0) = MkWord16X4 (minusWord16X8# u0 v0)
  timesF (MkWord16X4 u0) (MkWord16X4 v0) = MkWord16X4 (timesWord16X8# u0 v0)
  -- Currently, there is no negateWord16X8#
  absF x = x
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE absF #-}
instance Boolean (X4 Word16) where
  (MkWord16X4 u0) .&. (MkWord16X4 v0) = MkWord16X4 (andWord16X8# u0 v0)
  (MkWord16X4 u0) .|. (MkWord16X4 v0) = MkWord16X4 (orWord16X8# u0 v0)
  xor (MkWord16X4 u0) (MkWord16X4 v0) = MkWord16X4 (xorWord16X8# u0 v0)
  complement (MkWord16X4 u0) = MkWord16X4 (complementWord16X8# u0)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Word16) where
  shiftL (MkWord16X4 u0) (I# i) = MkWord16X4 (shiftLWord16X8# u0 i)
  shiftR (MkWord16X4 u0) (I# i) = MkWord16X4 (shiftRWord16X8# u0 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X4 Word16 where
  enumFromZero = MkWord16X4 (packWord16X8# (# 0#Word16, 1#Word16, 2#Word16, 3#Word16, 0#Word16, 0#Word16, 0#Word16, 0#Word16 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Word16 where
  indexByteArraySIMD# ba i = MkWord16X4 (packWord16X8# (# GHC.Exts.indexWord16Array# ba i, GHC.Exts.indexWord16Array# ba (i +# 1#), GHC.Exts.indexWord16Array# ba (i +# 2#), GHC.Exts.indexWord16Array# ba (i +# 3#), 0#Word16, 0#Word16, 0#Word16, 0#Word16 #))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord16Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord16Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord16Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord16Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord16X4 (packWord16X8# (# x0, x1, x2, x3, 0#Word16, 0#Word16, 0#Word16, 0#Word16 #)) #)
  writeByteArraySIMD# mba i (MkWord16X4 v0) s0 = case unpackWord16X8# v0 of (# x0, x1, x2, x3, _, _, _, _ #) -> case GHC.Exts.writeWord16Array# mba i x0 s0 of s1 -> case GHC.Exts.writeWord16Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord16Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeWord16Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Word16 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord16OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord16OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord16OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord16OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord16X4 (packWord16X8# (# x0, x1, x2, x3, 0#Word16, 0#Word16, 0#Word16, 0#Word16 #)) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord16X4 v0) = IO (\s0 -> case unpackWord16X8# v0 of (# x0, x1, x2, x3, _, _, _, _ #) -> case GHC.Exts.writeWord16OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeWord16OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord16OffAddr# addr (i +# 2#) x2 s2 of s3 -> case GHC.Exts.writeWord16OffAddr# addr (i +# 3#) x3 s3 of s4 -> (# s4, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Word32 = MkWord32X4 Word32X4#
instance PackX4 X4 Word32 where
  mkX4 (W32# x0) (W32# x1) (W32# x2) (W32# x3) = MkWord32X4 (packWord32X4# (# x0, x1, x2, x3 #))
  unpackX4 (MkWord32X4 v0) = case unpackWord32X4# v0 of (# x0, x1, x2, x3 #) -> (W32# x0, W32# x1, W32# x2, W32# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Word32 where
  broadcast (W32# x) = MkWord32X4 (broadcastWord32X4# x)
  {-# INLINE broadcast #-}
instance SelectableF X4 Word32 where
  selectF (MkBoolX4 !cond) (MkWord32X4 x0) (MkWord32X4 y0) = MkWord32X4 (selectWord32X4# cond x0 y0)
  {-# INLINE selectF #-}
instance (AllLessThan indices 4, ShuffleMany Word32X4# indices) => UnaryShuffleT indices X4 Word32 where
  unaryShuffle (MkWord32X4 x) = MkWord32X4 (shuffleMany# @_ @_ @indices (\_ -> x))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 8, ShuffleMany Word32X4# indices) => BinaryShuffleT indices X4 Word32 where
  binaryShuffle (MkWord32X4 x0) (MkWord32X4 x1) = MkWord32X4 (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 }))
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Word32 where
  eqF (MkWord32X4 u0) (MkWord32X4 v0) = MkBoolX4 $ (fromIntegral (eqWord32X4# u0 v0))
  {-# INLINE eqF #-}
instance OrderedF X4 Word32 where
  ltF (MkWord32X4 u0) (MkWord32X4 v0) = MkBoolX4 $ (fromIntegral (ltWord32X4# u0 v0))
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Word32) where
  type MinMaxIsCompatibleWithOrd (X4 Word32) = ()
  min (MkWord32X4 u0) (MkWord32X4 v0) = MkWord32X4 (minWord32X4# u0 v0)
  max (MkWord32X4 u0) (MkWord32X4 v0) = MkWord32X4 (maxWord32X4# u0 v0)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Word32 where
  plusF (MkWord32X4 u0) (MkWord32X4 v0) = MkWord32X4 (plusWord32X4# u0 v0)
  minusF (MkWord32X4 u0) (MkWord32X4 v0) = MkWord32X4 (minusWord32X4# u0 v0)
  timesF (MkWord32X4 u0) (MkWord32X4 v0) = MkWord32X4 (timesWord32X4# u0 v0)
  -- Currently, there is no negateWord32X4#
  absF x = x
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE absF #-}
instance Boolean (X4 Word32) where
  (MkWord32X4 u0) .&. (MkWord32X4 v0) = MkWord32X4 (andWord32X4# u0 v0)
  (MkWord32X4 u0) .|. (MkWord32X4 v0) = MkWord32X4 (orWord32X4# u0 v0)
  xor (MkWord32X4 u0) (MkWord32X4 v0) = MkWord32X4 (xorWord32X4# u0 v0)
  complement (MkWord32X4 u0) = MkWord32X4 (complementWord32X4# u0)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Word32) where
  shiftL (MkWord32X4 u0) (I# i) = MkWord32X4 (shiftLWord32X4# u0 i)
  shiftR (MkWord32X4 u0) (I# i) = MkWord32X4 (shiftRWord32X4# u0 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X4 Word32 where
  enumFromZero = MkWord32X4 (packWord32X4# (# 0#Word32, 1#Word32, 2#Word32, 3#Word32 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Word32 where
  indexByteArraySIMD# ba i = MkWord32X4 (indexWord32ArrayAsWord32X4# ba i)
  readByteArraySIMD# mba i s0 = case readWord32ArrayAsWord32X4# mba i s0 of (# s1, v0 #) -> (# s1, MkWord32X4 v0 #)
  writeByteArraySIMD# mba i (MkWord32X4 v0) s0 = writeWord32ArrayAsWord32X4# mba i v0 s0
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Word32 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readWord32OffAddrAsWord32X4# addr i s0 of (# s1, v0 #) -> (# s1, MkWord32X4 v0 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord32X4 v0) = IO (\s0 -> case writeWord32OffAddrAsWord32X4# addr i v0 s0 of s1 -> (# s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Word64 = MkWord64X4WithVec128 Word64X2# Word64X2#
instance PackX4 X4 Word64 where
  mkX4 (W64# x0) (W64# x1) (W64# x2) (W64# x3) = MkWord64X4WithVec128 (packWord64X2# (# x0, x1 #)) (packWord64X2# (# x2, x3 #))
  unpackX4 (MkWord64X4WithVec128 v0 v1) = case unpackWord64X2# v0 of (# x0, x1 #) -> case unpackWord64X2# v1 of (# x2, x3 #) -> (W64# x0, W64# x1, W64# x2, W64# x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Word64 where
  broadcast (W64# x) = let !v = broadcastWord64X2# x in MkWord64X4WithVec128 v v
  {-# INLINE broadcast #-}
instance SelectableF X4 Word64 where
  selectF (MkBoolX4 !cond) (MkWord64X4WithVec128 x0 x1) (MkWord64X4WithVec128 y0 y1) = MkWord64X4WithVec128 (selectWord64X2# (cond `unsafeShiftR` 0) x0 y0) (selectWord64X2# (cond `unsafeShiftR` 2) x1 y1)
  {-# INLINE selectF #-}
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, ShuffleMany Word64X2# [i0, i1], ShuffleMany Word64X2# [i2, i3]) => UnaryShuffleT [i0, i1, i2, i3] X4 Word64 where
  unaryShuffle (MkWord64X4WithVec128 x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkWord64X4WithVec128 (shuffleMany# @_ @_ @[i0, i1] sources) (shuffleMany# @_ @_ @[i2, i3] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, ShuffleMany Word64X2# [i0, i1], ShuffleMany Word64X2# [i2, i3]) => BinaryShuffleT [i0, i1, i2, i3] X4 Word64 where
  binaryShuffle (MkWord64X4WithVec128 x0 x1) (MkWord64X4WithVec128 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord64X4WithVec128 (shuffleMany# @_ @_ @[i0, i1] sources) (shuffleMany# @_ @_ @[i2, i3] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Word64 where
  eqF (MkWord64X4WithVec128 u0 u1) (MkWord64X4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (eqWord64X2# u0 v0)) .|. (fromIntegral (eqWord64X2# u1 v1) `unsafeShiftL` 2)
  {-# INLINE eqF #-}
instance OrderedF X4 Word64 where
  ltF (MkWord64X4WithVec128 u0 u1) (MkWord64X4WithVec128 v0 v1) = MkBoolX4 $ (fromIntegral (ltWord64X2# u0 v0)) .|. (fromIntegral (ltWord64X2# u1 v1) `unsafeShiftL` 2)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Word64) where
  type MinMaxIsCompatibleWithOrd (X4 Word64) = ()
  min (MkWord64X4WithVec128 u0 u1) (MkWord64X4WithVec128 v0 v1) = MkWord64X4WithVec128 (minWord64X2# u0 v0) (minWord64X2# u1 v1)
  max (MkWord64X4WithVec128 u0 u1) (MkWord64X4WithVec128 v0 v1) = MkWord64X4WithVec128 (maxWord64X2# u0 v0) (maxWord64X2# u1 v1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Word64 where
  plusF (MkWord64X4WithVec128 u0 u1) (MkWord64X4WithVec128 v0 v1) = MkWord64X4WithVec128 (plusWord64X2# u0 v0) (plusWord64X2# u1 v1)
  minusF (MkWord64X4WithVec128 u0 u1) (MkWord64X4WithVec128 v0 v1) = MkWord64X4WithVec128 (minusWord64X2# u0 v0) (minusWord64X2# u1 v1)
  timesF (MkWord64X4WithVec128 u0 u1) (MkWord64X4WithVec128 v0 v1) = MkWord64X4WithVec128 (timesWord64X2# u0 v0) (timesWord64X2# u1 v1)
  -- Currently, there is no negateWord64X2#
  absF x = x
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE absF #-}
instance Boolean (X4 Word64) where
  (MkWord64X4WithVec128 u0 u1) .&. (MkWord64X4WithVec128 v0 v1) = MkWord64X4WithVec128 (andWord64X2# u0 v0) (andWord64X2# u1 v1)
  (MkWord64X4WithVec128 u0 u1) .|. (MkWord64X4WithVec128 v0 v1) = MkWord64X4WithVec128 (orWord64X2# u0 v0) (orWord64X2# u1 v1)
  xor (MkWord64X4WithVec128 u0 u1) (MkWord64X4WithVec128 v0 v1) = MkWord64X4WithVec128 (xorWord64X2# u0 v0) (xorWord64X2# u1 v1)
  complement (MkWord64X4WithVec128 u0 u1) = MkWord64X4WithVec128 (complementWord64X2# u0) (complementWord64X2# u1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Word64) where
  shiftL (MkWord64X4WithVec128 u0 u1) (I# i) = MkWord64X4WithVec128 (shiftLWord64X2# u0 i) (shiftLWord64X2# u1 i)
  shiftR (MkWord64X4WithVec128 u0 u1) (I# i) = MkWord64X4WithVec128 (shiftRWord64X2# u0 i) (shiftRWord64X2# u1 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X4 Word64 where
  enumFromZero = MkWord64X4WithVec128 (packWord64X2# (# 0#Word64, 1#Word64 #)) (packWord64X2# (# 2#Word64, 3#Word64 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Word64 where
  indexByteArraySIMD# ba i = MkWord64X4WithVec128 (indexWord64ArrayAsWord64X2# ba i) (indexWord64ArrayAsWord64X2# ba (i +# 2#))
  readByteArraySIMD# mba i s0 = case readWord64ArrayAsWord64X2# mba i s0 of (# s1, v0 #) -> case readWord64ArrayAsWord64X2# mba (i +# 2#) s1 of (# s2, v1 #) -> (# s2, MkWord64X4WithVec128 v0 v1 #)
  writeByteArraySIMD# mba i (MkWord64X4WithVec128 v0 v1) s0 = case writeWord64ArrayAsWord64X2# mba i v0 s0 of s1 -> writeWord64ArrayAsWord64X2# mba (i +# 2#) v1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Word64 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readWord64OffAddrAsWord64X2# addr i s0 of (# s1, v0 #) -> case readWord64OffAddrAsWord64X2# addr (i +# 2#) s1 of (# s2, v1 #) -> (# s2, MkWord64X4WithVec128 v0 v1 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord64X4WithVec128 v0 v1) = IO (\s0 -> case writeWord64OffAddrAsWord64X2# addr i v0 s0 of s1 -> case writeWord64OffAddrAsWord64X2# addr (i +# 2#) v1 s1 of s2 -> (# s2, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
#else
-- The NCG of GHC 9.12 does not support integer vectors
instance ImplementationDescription X4 where
  implementationDescription _ = "X4;maxBits(Float,Double)=128,maxBits(other)=0"
data instance X4 Int8 = MkInt8X4WithElems !Int8 !Int8 !Int8 !Int8
instance PackX4 X4 Int8 where
  mkX4 = MkInt8X4WithElems
  unpackX4 (MkInt8X4WithElems x0 x1 x2 x3) = (x0, x1, x2, x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Int8 where
  broadcast !x = MkInt8X4WithElems x x x x
  {-# INLINE broadcast #-}
instance SelectableF X4 Int8 where
  selectF (MkBoolX4 !cond) (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1) (if testBit cond 2 then x2 else y2) (if testBit cond 3 then x3 else y3)
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, Pick Int8 i0, Pick Int8 i1, Pick Int8 i2, Pick Int8 i3) => UnaryShuffleT [i0, i1, i2, i3] X4 Int8 where
  unaryShuffle (MkInt8X4WithElems x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt8X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, Pick Int8 i0, Pick Int8 i1, Pick Int8 i2, Pick Int8 i3) => BinaryShuffleT [i0, i1, i2, i3] X4 Int8 where
  binaryShuffle (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkInt8X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Int8 where
  eqF (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = mkX4 (x0 == y0) (x1 == y1) (x2 == y2) (x3 == y3)
  {-# INLINE eqF #-}
instance OrderedF X4 Int8 where
  ltF (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = mkX4 (x0 < y0) (x1 < y1) (x2 < y2) (x3 < y3)
  leF (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = mkX4 (x0 <= y0) (x1 <= y1) (x2 <= y2) (x3 <= y3)
  gtF (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = mkX4 (x0 > y0) (x1 > y1) (x2 > y2) (x3 > y3)
  geF (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = mkX4 (x0 >= y0) (x1 >= y1) (x2 >= y2) (x3 >= y3)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Int8) where
  type MinMaxIsCompatibleWithOrd (X4 Int8) = ()
  min (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (min x0 y0) (min x1 y1) (min x2 y2) (min x3 y3)
  max (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (max x0 y0) (max x1 y1) (max x2 y2) (max x3 y3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Int8 where
  plusF (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (x0 + y0) (x1 + y1) (x2 + y2) (x3 + y3)
  minusF (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (x0 - y0) (x1 - y1) (x2 - y2) (x3 - y3)
  timesF (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (x0 * y0) (x1 * y1) (x2 * y2) (x3 * y3)
  negateF (MkInt8X4WithElems x0 x1 x2 x3) = MkInt8X4WithElems (- x0) (- x1) (- x2) (- x3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X4 Int8) where
  (MkInt8X4WithElems x0 x1 x2 x3) .&. (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (x0 .&. y0) (x1 .&. y1) (x2 .&. y2) (x3 .&. y3)
  (MkInt8X4WithElems x0 x1 x2 x3) .|. (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (x0 .|. y0) (x1 .|. y1) (x2 .|. y2) (x3 .|. y3)
  xor (MkInt8X4WithElems x0 x1 x2 x3) (MkInt8X4WithElems y0 y1 y2 y3) = MkInt8X4WithElems (xor x0 y0) (xor x1 y1) (xor x2 y2) (xor x3 y3)
  complement (MkInt8X4WithElems x0 x1 x2 x3) = MkInt8X4WithElems (complement x0) (complement x1) (complement x2) (complement x3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Int8) where
  shiftL (MkInt8X4WithElems x0 x1 x2 x3) !i = MkInt8X4WithElems (shiftL x0 i) (shiftL x1 i) (shiftL x2 i) (shiftL x3 i)
  unsafeShiftL (MkInt8X4WithElems x0 x1 x2 x3) !i = MkInt8X4WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i) (unsafeShiftL x2 i) (unsafeShiftL x3 i)
  shiftR (MkInt8X4WithElems x0 x1 x2 x3) !i = MkInt8X4WithElems (shiftR x0 i) (shiftR x1 i) (shiftR x2 i) (shiftR x3 i)
  unsafeShiftR (MkInt8X4WithElems x0 x1 x2 x3) !i = MkInt8X4WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i) (unsafeShiftR x2 i) (unsafeShiftR x3 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X4 Int8 where
  enumFromZero = MkInt8X4WithElems 0 1 2 3
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Int8 where
  indexByteArraySIMD# ba i = MkInt8X4WithElems (I8# (GHC.Exts.indexInt8Array# ba i)) (I8# (GHC.Exts.indexInt8Array# ba (i +# 1#))) (I8# (GHC.Exts.indexInt8Array# ba (i +# 2#))) (I8# (GHC.Exts.indexInt8Array# ba (i +# 3#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt8Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt8Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt8Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt8Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt8X4WithElems (I8# x0) (I8# x1) (I8# x2) (I8# x3) #)
  writeByteArraySIMD# mba i (MkInt8X4WithElems (I8# x0) (I8# x1) (I8# x2) (I8# x3)) s0 = case GHC.Exts.writeInt8Array# mba i x0 s0 of s1 -> case GHC.Exts.writeInt8Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt8Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeInt8Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Int8 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt8OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt8OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt8OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt8OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt8X4WithElems (I8# x0) (I8# x1) (I8# x2) (I8# x3) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt8X4WithElems (I8# x0) (I8# x1) (I8# x2) (I8# x3)) = IO (\s0 -> case GHC.Exts.writeInt8OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeInt8OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt8OffAddr# addr (i +# 2#) x2 s2 of s3 -> (# GHC.Exts.writeInt8OffAddr# addr (i +# 3#) x3 s3, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Int16 = MkInt16X4WithElems !Int16 !Int16 !Int16 !Int16
instance PackX4 X4 Int16 where
  mkX4 = MkInt16X4WithElems
  unpackX4 (MkInt16X4WithElems x0 x1 x2 x3) = (x0, x1, x2, x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Int16 where
  broadcast !x = MkInt16X4WithElems x x x x
  {-# INLINE broadcast #-}
instance SelectableF X4 Int16 where
  selectF (MkBoolX4 !cond) (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1) (if testBit cond 2 then x2 else y2) (if testBit cond 3 then x3 else y3)
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, Pick Int16 i0, Pick Int16 i1, Pick Int16 i2, Pick Int16 i3) => UnaryShuffleT [i0, i1, i2, i3] X4 Int16 where
  unaryShuffle (MkInt16X4WithElems x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt16X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, Pick Int16 i0, Pick Int16 i1, Pick Int16 i2, Pick Int16 i3) => BinaryShuffleT [i0, i1, i2, i3] X4 Int16 where
  binaryShuffle (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkInt16X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Int16 where
  eqF (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = mkX4 (x0 == y0) (x1 == y1) (x2 == y2) (x3 == y3)
  {-# INLINE eqF #-}
instance OrderedF X4 Int16 where
  ltF (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = mkX4 (x0 < y0) (x1 < y1) (x2 < y2) (x3 < y3)
  leF (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = mkX4 (x0 <= y0) (x1 <= y1) (x2 <= y2) (x3 <= y3)
  gtF (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = mkX4 (x0 > y0) (x1 > y1) (x2 > y2) (x3 > y3)
  geF (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = mkX4 (x0 >= y0) (x1 >= y1) (x2 >= y2) (x3 >= y3)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Int16) where
  type MinMaxIsCompatibleWithOrd (X4 Int16) = ()
  min (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (min x0 y0) (min x1 y1) (min x2 y2) (min x3 y3)
  max (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (max x0 y0) (max x1 y1) (max x2 y2) (max x3 y3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Int16 where
  plusF (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (x0 + y0) (x1 + y1) (x2 + y2) (x3 + y3)
  minusF (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (x0 - y0) (x1 - y1) (x2 - y2) (x3 - y3)
  timesF (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (x0 * y0) (x1 * y1) (x2 * y2) (x3 * y3)
  negateF (MkInt16X4WithElems x0 x1 x2 x3) = MkInt16X4WithElems (- x0) (- x1) (- x2) (- x3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X4 Int16) where
  (MkInt16X4WithElems x0 x1 x2 x3) .&. (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (x0 .&. y0) (x1 .&. y1) (x2 .&. y2) (x3 .&. y3)
  (MkInt16X4WithElems x0 x1 x2 x3) .|. (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (x0 .|. y0) (x1 .|. y1) (x2 .|. y2) (x3 .|. y3)
  xor (MkInt16X4WithElems x0 x1 x2 x3) (MkInt16X4WithElems y0 y1 y2 y3) = MkInt16X4WithElems (xor x0 y0) (xor x1 y1) (xor x2 y2) (xor x3 y3)
  complement (MkInt16X4WithElems x0 x1 x2 x3) = MkInt16X4WithElems (complement x0) (complement x1) (complement x2) (complement x3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Int16) where
  shiftL (MkInt16X4WithElems x0 x1 x2 x3) !i = MkInt16X4WithElems (shiftL x0 i) (shiftL x1 i) (shiftL x2 i) (shiftL x3 i)
  unsafeShiftL (MkInt16X4WithElems x0 x1 x2 x3) !i = MkInt16X4WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i) (unsafeShiftL x2 i) (unsafeShiftL x3 i)
  shiftR (MkInt16X4WithElems x0 x1 x2 x3) !i = MkInt16X4WithElems (shiftR x0 i) (shiftR x1 i) (shiftR x2 i) (shiftR x3 i)
  unsafeShiftR (MkInt16X4WithElems x0 x1 x2 x3) !i = MkInt16X4WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i) (unsafeShiftR x2 i) (unsafeShiftR x3 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X4 Int16 where
  enumFromZero = MkInt16X4WithElems 0 1 2 3
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Int16 where
  indexByteArraySIMD# ba i = MkInt16X4WithElems (I16# (GHC.Exts.indexInt16Array# ba i)) (I16# (GHC.Exts.indexInt16Array# ba (i +# 1#))) (I16# (GHC.Exts.indexInt16Array# ba (i +# 2#))) (I16# (GHC.Exts.indexInt16Array# ba (i +# 3#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt16Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt16Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt16Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt16Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt16X4WithElems (I16# x0) (I16# x1) (I16# x2) (I16# x3) #)
  writeByteArraySIMD# mba i (MkInt16X4WithElems (I16# x0) (I16# x1) (I16# x2) (I16# x3)) s0 = case GHC.Exts.writeInt16Array# mba i x0 s0 of s1 -> case GHC.Exts.writeInt16Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt16Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeInt16Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Int16 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt16OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt16OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt16OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt16OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt16X4WithElems (I16# x0) (I16# x1) (I16# x2) (I16# x3) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt16X4WithElems (I16# x0) (I16# x1) (I16# x2) (I16# x3)) = IO (\s0 -> case GHC.Exts.writeInt16OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeInt16OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt16OffAddr# addr (i +# 2#) x2 s2 of s3 -> (# GHC.Exts.writeInt16OffAddr# addr (i +# 3#) x3 s3, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Int32 = MkInt32X4WithElems !Int32 !Int32 !Int32 !Int32
instance PackX4 X4 Int32 where
  mkX4 = MkInt32X4WithElems
  unpackX4 (MkInt32X4WithElems x0 x1 x2 x3) = (x0, x1, x2, x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Int32 where
  broadcast !x = MkInt32X4WithElems x x x x
  {-# INLINE broadcast #-}
instance SelectableF X4 Int32 where
  selectF (MkBoolX4 !cond) (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1) (if testBit cond 2 then x2 else y2) (if testBit cond 3 then x3 else y3)
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, Pick Int32 i0, Pick Int32 i1, Pick Int32 i2, Pick Int32 i3) => UnaryShuffleT [i0, i1, i2, i3] X4 Int32 where
  unaryShuffle (MkInt32X4WithElems x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt32X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, Pick Int32 i0, Pick Int32 i1, Pick Int32 i2, Pick Int32 i3) => BinaryShuffleT [i0, i1, i2, i3] X4 Int32 where
  binaryShuffle (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkInt32X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Int32 where
  eqF (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = mkX4 (x0 == y0) (x1 == y1) (x2 == y2) (x3 == y3)
  {-# INLINE eqF #-}
instance OrderedF X4 Int32 where
  ltF (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = mkX4 (x0 < y0) (x1 < y1) (x2 < y2) (x3 < y3)
  leF (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = mkX4 (x0 <= y0) (x1 <= y1) (x2 <= y2) (x3 <= y3)
  gtF (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = mkX4 (x0 > y0) (x1 > y1) (x2 > y2) (x3 > y3)
  geF (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = mkX4 (x0 >= y0) (x1 >= y1) (x2 >= y2) (x3 >= y3)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Int32) where
  type MinMaxIsCompatibleWithOrd (X4 Int32) = ()
  min (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (min x0 y0) (min x1 y1) (min x2 y2) (min x3 y3)
  max (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (max x0 y0) (max x1 y1) (max x2 y2) (max x3 y3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Int32 where
  plusF (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (x0 + y0) (x1 + y1) (x2 + y2) (x3 + y3)
  minusF (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (x0 - y0) (x1 - y1) (x2 - y2) (x3 - y3)
  timesF (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (x0 * y0) (x1 * y1) (x2 * y2) (x3 * y3)
  negateF (MkInt32X4WithElems x0 x1 x2 x3) = MkInt32X4WithElems (- x0) (- x1) (- x2) (- x3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X4 Int32) where
  (MkInt32X4WithElems x0 x1 x2 x3) .&. (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (x0 .&. y0) (x1 .&. y1) (x2 .&. y2) (x3 .&. y3)
  (MkInt32X4WithElems x0 x1 x2 x3) .|. (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (x0 .|. y0) (x1 .|. y1) (x2 .|. y2) (x3 .|. y3)
  xor (MkInt32X4WithElems x0 x1 x2 x3) (MkInt32X4WithElems y0 y1 y2 y3) = MkInt32X4WithElems (xor x0 y0) (xor x1 y1) (xor x2 y2) (xor x3 y3)
  complement (MkInt32X4WithElems x0 x1 x2 x3) = MkInt32X4WithElems (complement x0) (complement x1) (complement x2) (complement x3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Int32) where
  shiftL (MkInt32X4WithElems x0 x1 x2 x3) !i = MkInt32X4WithElems (shiftL x0 i) (shiftL x1 i) (shiftL x2 i) (shiftL x3 i)
  unsafeShiftL (MkInt32X4WithElems x0 x1 x2 x3) !i = MkInt32X4WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i) (unsafeShiftL x2 i) (unsafeShiftL x3 i)
  shiftR (MkInt32X4WithElems x0 x1 x2 x3) !i = MkInt32X4WithElems (shiftR x0 i) (shiftR x1 i) (shiftR x2 i) (shiftR x3 i)
  unsafeShiftR (MkInt32X4WithElems x0 x1 x2 x3) !i = MkInt32X4WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i) (unsafeShiftR x2 i) (unsafeShiftR x3 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X4 Int32 where
  enumFromZero = MkInt32X4WithElems 0 1 2 3
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Int32 where
  indexByteArraySIMD# ba i = MkInt32X4WithElems (I32# (GHC.Exts.indexInt32Array# ba i)) (I32# (GHC.Exts.indexInt32Array# ba (i +# 1#))) (I32# (GHC.Exts.indexInt32Array# ba (i +# 2#))) (I32# (GHC.Exts.indexInt32Array# ba (i +# 3#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt32Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt32Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt32Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt32Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt32X4WithElems (I32# x0) (I32# x1) (I32# x2) (I32# x3) #)
  writeByteArraySIMD# mba i (MkInt32X4WithElems (I32# x0) (I32# x1) (I32# x2) (I32# x3)) s0 = case GHC.Exts.writeInt32Array# mba i x0 s0 of s1 -> case GHC.Exts.writeInt32Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt32Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeInt32Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Int32 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt32OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt32OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt32OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt32OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt32X4WithElems (I32# x0) (I32# x1) (I32# x2) (I32# x3) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt32X4WithElems (I32# x0) (I32# x1) (I32# x2) (I32# x3)) = IO (\s0 -> case GHC.Exts.writeInt32OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeInt32OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt32OffAddr# addr (i +# 2#) x2 s2 of s3 -> (# GHC.Exts.writeInt32OffAddr# addr (i +# 3#) x3 s3, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Int64 = MkInt64X4WithElems !Int64 !Int64 !Int64 !Int64
instance PackX4 X4 Int64 where
  mkX4 = MkInt64X4WithElems
  unpackX4 (MkInt64X4WithElems x0 x1 x2 x3) = (x0, x1, x2, x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Int64 where
  broadcast !x = MkInt64X4WithElems x x x x
  {-# INLINE broadcast #-}
instance SelectableF X4 Int64 where
  selectF (MkBoolX4 !cond) (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1) (if testBit cond 2 then x2 else y2) (if testBit cond 3 then x3 else y3)
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, Pick Int64 i0, Pick Int64 i1, Pick Int64 i2, Pick Int64 i3) => UnaryShuffleT [i0, i1, i2, i3] X4 Int64 where
  unaryShuffle (MkInt64X4WithElems x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt64X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, Pick Int64 i0, Pick Int64 i1, Pick Int64 i2, Pick Int64 i3) => BinaryShuffleT [i0, i1, i2, i3] X4 Int64 where
  binaryShuffle (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkInt64X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Int64 where
  eqF (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = mkX4 (x0 == y0) (x1 == y1) (x2 == y2) (x3 == y3)
  {-# INLINE eqF #-}
instance OrderedF X4 Int64 where
  ltF (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = mkX4 (x0 < y0) (x1 < y1) (x2 < y2) (x3 < y3)
  leF (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = mkX4 (x0 <= y0) (x1 <= y1) (x2 <= y2) (x3 <= y3)
  gtF (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = mkX4 (x0 > y0) (x1 > y1) (x2 > y2) (x3 > y3)
  geF (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = mkX4 (x0 >= y0) (x1 >= y1) (x2 >= y2) (x3 >= y3)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Int64) where
  type MinMaxIsCompatibleWithOrd (X4 Int64) = ()
  min (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (min x0 y0) (min x1 y1) (min x2 y2) (min x3 y3)
  max (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (max x0 y0) (max x1 y1) (max x2 y2) (max x3 y3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Int64 where
  plusF (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (x0 + y0) (x1 + y1) (x2 + y2) (x3 + y3)
  minusF (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (x0 - y0) (x1 - y1) (x2 - y2) (x3 - y3)
  timesF (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (x0 * y0) (x1 * y1) (x2 * y2) (x3 * y3)
  negateF (MkInt64X4WithElems x0 x1 x2 x3) = MkInt64X4WithElems (- x0) (- x1) (- x2) (- x3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X4 Int64) where
  (MkInt64X4WithElems x0 x1 x2 x3) .&. (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (x0 .&. y0) (x1 .&. y1) (x2 .&. y2) (x3 .&. y3)
  (MkInt64X4WithElems x0 x1 x2 x3) .|. (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (x0 .|. y0) (x1 .|. y1) (x2 .|. y2) (x3 .|. y3)
  xor (MkInt64X4WithElems x0 x1 x2 x3) (MkInt64X4WithElems y0 y1 y2 y3) = MkInt64X4WithElems (xor x0 y0) (xor x1 y1) (xor x2 y2) (xor x3 y3)
  complement (MkInt64X4WithElems x0 x1 x2 x3) = MkInt64X4WithElems (complement x0) (complement x1) (complement x2) (complement x3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Int64) where
  shiftL (MkInt64X4WithElems x0 x1 x2 x3) !i = MkInt64X4WithElems (shiftL x0 i) (shiftL x1 i) (shiftL x2 i) (shiftL x3 i)
  unsafeShiftL (MkInt64X4WithElems x0 x1 x2 x3) !i = MkInt64X4WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i) (unsafeShiftL x2 i) (unsafeShiftL x3 i)
  shiftR (MkInt64X4WithElems x0 x1 x2 x3) !i = MkInt64X4WithElems (shiftR x0 i) (shiftR x1 i) (shiftR x2 i) (shiftR x3 i)
  unsafeShiftR (MkInt64X4WithElems x0 x1 x2 x3) !i = MkInt64X4WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i) (unsafeShiftR x2 i) (unsafeShiftR x3 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X4 Int64 where
  enumFromZero = MkInt64X4WithElems 0 1 2 3
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Int64 where
  indexByteArraySIMD# ba i = MkInt64X4WithElems (I64# (GHC.Exts.indexInt64Array# ba i)) (I64# (GHC.Exts.indexInt64Array# ba (i +# 1#))) (I64# (GHC.Exts.indexInt64Array# ba (i +# 2#))) (I64# (GHC.Exts.indexInt64Array# ba (i +# 3#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt64Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt64Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt64Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt64Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt64X4WithElems (I64# x0) (I64# x1) (I64# x2) (I64# x3) #)
  writeByteArraySIMD# mba i (MkInt64X4WithElems (I64# x0) (I64# x1) (I64# x2) (I64# x3)) s0 = case GHC.Exts.writeInt64Array# mba i x0 s0 of s1 -> case GHC.Exts.writeInt64Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt64Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeInt64Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Int64 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt64OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt64OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readInt64OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readInt64OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkInt64X4WithElems (I64# x0) (I64# x1) (I64# x2) (I64# x3) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt64X4WithElems (I64# x0) (I64# x1) (I64# x2) (I64# x3)) = IO (\s0 -> case GHC.Exts.writeInt64OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeInt64OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeInt64OffAddr# addr (i +# 2#) x2 s2 of s3 -> (# GHC.Exts.writeInt64OffAddr# addr (i +# 3#) x3 s3, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Word8 = MkWord8X4WithElems !Word8 !Word8 !Word8 !Word8
instance PackX4 X4 Word8 where
  mkX4 = MkWord8X4WithElems
  unpackX4 (MkWord8X4WithElems x0 x1 x2 x3) = (x0, x1, x2, x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Word8 where
  broadcast !x = MkWord8X4WithElems x x x x
  {-# INLINE broadcast #-}
instance SelectableF X4 Word8 where
  selectF (MkBoolX4 !cond) (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1) (if testBit cond 2 then x2 else y2) (if testBit cond 3 then x3 else y3)
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, Pick Word8 i0, Pick Word8 i1, Pick Word8 i2, Pick Word8 i3) => UnaryShuffleT [i0, i1, i2, i3] X4 Word8 where
  unaryShuffle (MkWord8X4WithElems x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord8X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, Pick Word8 i0, Pick Word8 i1, Pick Word8 i2, Pick Word8 i3) => BinaryShuffleT [i0, i1, i2, i3] X4 Word8 where
  binaryShuffle (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkWord8X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Word8 where
  eqF (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = mkX4 (x0 == y0) (x1 == y1) (x2 == y2) (x3 == y3)
  {-# INLINE eqF #-}
instance OrderedF X4 Word8 where
  ltF (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = mkX4 (x0 < y0) (x1 < y1) (x2 < y2) (x3 < y3)
  leF (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = mkX4 (x0 <= y0) (x1 <= y1) (x2 <= y2) (x3 <= y3)
  gtF (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = mkX4 (x0 > y0) (x1 > y1) (x2 > y2) (x3 > y3)
  geF (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = mkX4 (x0 >= y0) (x1 >= y1) (x2 >= y2) (x3 >= y3)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Word8) where
  type MinMaxIsCompatibleWithOrd (X4 Word8) = ()
  min (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (min x0 y0) (min x1 y1) (min x2 y2) (min x3 y3)
  max (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (max x0 y0) (max x1 y1) (max x2 y2) (max x3 y3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Word8 where
  plusF (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (x0 + y0) (x1 + y1) (x2 + y2) (x3 + y3)
  minusF (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (x0 - y0) (x1 - y1) (x2 - y2) (x3 - y3)
  timesF (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (x0 * y0) (x1 * y1) (x2 * y2) (x3 * y3)
  negateF (MkWord8X4WithElems x0 x1 x2 x3) = MkWord8X4WithElems (- x0) (- x1) (- x2) (- x3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X4 Word8) where
  (MkWord8X4WithElems x0 x1 x2 x3) .&. (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (x0 .&. y0) (x1 .&. y1) (x2 .&. y2) (x3 .&. y3)
  (MkWord8X4WithElems x0 x1 x2 x3) .|. (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (x0 .|. y0) (x1 .|. y1) (x2 .|. y2) (x3 .|. y3)
  xor (MkWord8X4WithElems x0 x1 x2 x3) (MkWord8X4WithElems y0 y1 y2 y3) = MkWord8X4WithElems (xor x0 y0) (xor x1 y1) (xor x2 y2) (xor x3 y3)
  complement (MkWord8X4WithElems x0 x1 x2 x3) = MkWord8X4WithElems (complement x0) (complement x1) (complement x2) (complement x3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Word8) where
  shiftL (MkWord8X4WithElems x0 x1 x2 x3) !i = MkWord8X4WithElems (shiftL x0 i) (shiftL x1 i) (shiftL x2 i) (shiftL x3 i)
  unsafeShiftL (MkWord8X4WithElems x0 x1 x2 x3) !i = MkWord8X4WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i) (unsafeShiftL x2 i) (unsafeShiftL x3 i)
  shiftR (MkWord8X4WithElems x0 x1 x2 x3) !i = MkWord8X4WithElems (shiftR x0 i) (shiftR x1 i) (shiftR x2 i) (shiftR x3 i)
  unsafeShiftR (MkWord8X4WithElems x0 x1 x2 x3) !i = MkWord8X4WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i) (unsafeShiftR x2 i) (unsafeShiftR x3 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X4 Word8 where
  enumFromZero = MkWord8X4WithElems 0 1 2 3
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Word8 where
  indexByteArraySIMD# ba i = MkWord8X4WithElems (W8# (GHC.Exts.indexWord8Array# ba i)) (W8# (GHC.Exts.indexWord8Array# ba (i +# 1#))) (W8# (GHC.Exts.indexWord8Array# ba (i +# 2#))) (W8# (GHC.Exts.indexWord8Array# ba (i +# 3#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord8Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord8Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord8Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord8Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord8X4WithElems (W8# x0) (W8# x1) (W8# x2) (W8# x3) #)
  writeByteArraySIMD# mba i (MkWord8X4WithElems (W8# x0) (W8# x1) (W8# x2) (W8# x3)) s0 = case GHC.Exts.writeWord8Array# mba i x0 s0 of s1 -> case GHC.Exts.writeWord8Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord8Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeWord8Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Word8 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord8OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord8OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord8OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord8OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord8X4WithElems (W8# x0) (W8# x1) (W8# x2) (W8# x3) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord8X4WithElems (W8# x0) (W8# x1) (W8# x2) (W8# x3)) = IO (\s0 -> case GHC.Exts.writeWord8OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeWord8OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord8OffAddr# addr (i +# 2#) x2 s2 of s3 -> (# GHC.Exts.writeWord8OffAddr# addr (i +# 3#) x3 s3, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Word16 = MkWord16X4WithElems !Word16 !Word16 !Word16 !Word16
instance PackX4 X4 Word16 where
  mkX4 = MkWord16X4WithElems
  unpackX4 (MkWord16X4WithElems x0 x1 x2 x3) = (x0, x1, x2, x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Word16 where
  broadcast !x = MkWord16X4WithElems x x x x
  {-# INLINE broadcast #-}
instance SelectableF X4 Word16 where
  selectF (MkBoolX4 !cond) (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1) (if testBit cond 2 then x2 else y2) (if testBit cond 3 then x3 else y3)
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, Pick Word16 i0, Pick Word16 i1, Pick Word16 i2, Pick Word16 i3) => UnaryShuffleT [i0, i1, i2, i3] X4 Word16 where
  unaryShuffle (MkWord16X4WithElems x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord16X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, Pick Word16 i0, Pick Word16 i1, Pick Word16 i2, Pick Word16 i3) => BinaryShuffleT [i0, i1, i2, i3] X4 Word16 where
  binaryShuffle (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkWord16X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Word16 where
  eqF (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = mkX4 (x0 == y0) (x1 == y1) (x2 == y2) (x3 == y3)
  {-# INLINE eqF #-}
instance OrderedF X4 Word16 where
  ltF (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = mkX4 (x0 < y0) (x1 < y1) (x2 < y2) (x3 < y3)
  leF (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = mkX4 (x0 <= y0) (x1 <= y1) (x2 <= y2) (x3 <= y3)
  gtF (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = mkX4 (x0 > y0) (x1 > y1) (x2 > y2) (x3 > y3)
  geF (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = mkX4 (x0 >= y0) (x1 >= y1) (x2 >= y2) (x3 >= y3)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Word16) where
  type MinMaxIsCompatibleWithOrd (X4 Word16) = ()
  min (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (min x0 y0) (min x1 y1) (min x2 y2) (min x3 y3)
  max (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (max x0 y0) (max x1 y1) (max x2 y2) (max x3 y3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Word16 where
  plusF (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (x0 + y0) (x1 + y1) (x2 + y2) (x3 + y3)
  minusF (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (x0 - y0) (x1 - y1) (x2 - y2) (x3 - y3)
  timesF (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (x0 * y0) (x1 * y1) (x2 * y2) (x3 * y3)
  negateF (MkWord16X4WithElems x0 x1 x2 x3) = MkWord16X4WithElems (- x0) (- x1) (- x2) (- x3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X4 Word16) where
  (MkWord16X4WithElems x0 x1 x2 x3) .&. (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (x0 .&. y0) (x1 .&. y1) (x2 .&. y2) (x3 .&. y3)
  (MkWord16X4WithElems x0 x1 x2 x3) .|. (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (x0 .|. y0) (x1 .|. y1) (x2 .|. y2) (x3 .|. y3)
  xor (MkWord16X4WithElems x0 x1 x2 x3) (MkWord16X4WithElems y0 y1 y2 y3) = MkWord16X4WithElems (xor x0 y0) (xor x1 y1) (xor x2 y2) (xor x3 y3)
  complement (MkWord16X4WithElems x0 x1 x2 x3) = MkWord16X4WithElems (complement x0) (complement x1) (complement x2) (complement x3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Word16) where
  shiftL (MkWord16X4WithElems x0 x1 x2 x3) !i = MkWord16X4WithElems (shiftL x0 i) (shiftL x1 i) (shiftL x2 i) (shiftL x3 i)
  unsafeShiftL (MkWord16X4WithElems x0 x1 x2 x3) !i = MkWord16X4WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i) (unsafeShiftL x2 i) (unsafeShiftL x3 i)
  shiftR (MkWord16X4WithElems x0 x1 x2 x3) !i = MkWord16X4WithElems (shiftR x0 i) (shiftR x1 i) (shiftR x2 i) (shiftR x3 i)
  unsafeShiftR (MkWord16X4WithElems x0 x1 x2 x3) !i = MkWord16X4WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i) (unsafeShiftR x2 i) (unsafeShiftR x3 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X4 Word16 where
  enumFromZero = MkWord16X4WithElems 0 1 2 3
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Word16 where
  indexByteArraySIMD# ba i = MkWord16X4WithElems (W16# (GHC.Exts.indexWord16Array# ba i)) (W16# (GHC.Exts.indexWord16Array# ba (i +# 1#))) (W16# (GHC.Exts.indexWord16Array# ba (i +# 2#))) (W16# (GHC.Exts.indexWord16Array# ba (i +# 3#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord16Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord16Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord16Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord16Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord16X4WithElems (W16# x0) (W16# x1) (W16# x2) (W16# x3) #)
  writeByteArraySIMD# mba i (MkWord16X4WithElems (W16# x0) (W16# x1) (W16# x2) (W16# x3)) s0 = case GHC.Exts.writeWord16Array# mba i x0 s0 of s1 -> case GHC.Exts.writeWord16Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord16Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeWord16Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Word16 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord16OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord16OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord16OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord16OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord16X4WithElems (W16# x0) (W16# x1) (W16# x2) (W16# x3) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord16X4WithElems (W16# x0) (W16# x1) (W16# x2) (W16# x3)) = IO (\s0 -> case GHC.Exts.writeWord16OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeWord16OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord16OffAddr# addr (i +# 2#) x2 s2 of s3 -> (# GHC.Exts.writeWord16OffAddr# addr (i +# 3#) x3 s3, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Word32 = MkWord32X4WithElems !Word32 !Word32 !Word32 !Word32
instance PackX4 X4 Word32 where
  mkX4 = MkWord32X4WithElems
  unpackX4 (MkWord32X4WithElems x0 x1 x2 x3) = (x0, x1, x2, x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Word32 where
  broadcast !x = MkWord32X4WithElems x x x x
  {-# INLINE broadcast #-}
instance SelectableF X4 Word32 where
  selectF (MkBoolX4 !cond) (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1) (if testBit cond 2 then x2 else y2) (if testBit cond 3 then x3 else y3)
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, Pick Word32 i0, Pick Word32 i1, Pick Word32 i2, Pick Word32 i3) => UnaryShuffleT [i0, i1, i2, i3] X4 Word32 where
  unaryShuffle (MkWord32X4WithElems x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord32X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, Pick Word32 i0, Pick Word32 i1, Pick Word32 i2, Pick Word32 i3) => BinaryShuffleT [i0, i1, i2, i3] X4 Word32 where
  binaryShuffle (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkWord32X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Word32 where
  eqF (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = mkX4 (x0 == y0) (x1 == y1) (x2 == y2) (x3 == y3)
  {-# INLINE eqF #-}
instance OrderedF X4 Word32 where
  ltF (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = mkX4 (x0 < y0) (x1 < y1) (x2 < y2) (x3 < y3)
  leF (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = mkX4 (x0 <= y0) (x1 <= y1) (x2 <= y2) (x3 <= y3)
  gtF (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = mkX4 (x0 > y0) (x1 > y1) (x2 > y2) (x3 > y3)
  geF (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = mkX4 (x0 >= y0) (x1 >= y1) (x2 >= y2) (x3 >= y3)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Word32) where
  type MinMaxIsCompatibleWithOrd (X4 Word32) = ()
  min (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (min x0 y0) (min x1 y1) (min x2 y2) (min x3 y3)
  max (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (max x0 y0) (max x1 y1) (max x2 y2) (max x3 y3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Word32 where
  plusF (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (x0 + y0) (x1 + y1) (x2 + y2) (x3 + y3)
  minusF (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (x0 - y0) (x1 - y1) (x2 - y2) (x3 - y3)
  timesF (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (x0 * y0) (x1 * y1) (x2 * y2) (x3 * y3)
  negateF (MkWord32X4WithElems x0 x1 x2 x3) = MkWord32X4WithElems (- x0) (- x1) (- x2) (- x3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X4 Word32) where
  (MkWord32X4WithElems x0 x1 x2 x3) .&. (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (x0 .&. y0) (x1 .&. y1) (x2 .&. y2) (x3 .&. y3)
  (MkWord32X4WithElems x0 x1 x2 x3) .|. (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (x0 .|. y0) (x1 .|. y1) (x2 .|. y2) (x3 .|. y3)
  xor (MkWord32X4WithElems x0 x1 x2 x3) (MkWord32X4WithElems y0 y1 y2 y3) = MkWord32X4WithElems (xor x0 y0) (xor x1 y1) (xor x2 y2) (xor x3 y3)
  complement (MkWord32X4WithElems x0 x1 x2 x3) = MkWord32X4WithElems (complement x0) (complement x1) (complement x2) (complement x3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Word32) where
  shiftL (MkWord32X4WithElems x0 x1 x2 x3) !i = MkWord32X4WithElems (shiftL x0 i) (shiftL x1 i) (shiftL x2 i) (shiftL x3 i)
  unsafeShiftL (MkWord32X4WithElems x0 x1 x2 x3) !i = MkWord32X4WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i) (unsafeShiftL x2 i) (unsafeShiftL x3 i)
  shiftR (MkWord32X4WithElems x0 x1 x2 x3) !i = MkWord32X4WithElems (shiftR x0 i) (shiftR x1 i) (shiftR x2 i) (shiftR x3 i)
  unsafeShiftR (MkWord32X4WithElems x0 x1 x2 x3) !i = MkWord32X4WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i) (unsafeShiftR x2 i) (unsafeShiftR x3 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X4 Word32 where
  enumFromZero = MkWord32X4WithElems 0 1 2 3
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Word32 where
  indexByteArraySIMD# ba i = MkWord32X4WithElems (W32# (GHC.Exts.indexWord32Array# ba i)) (W32# (GHC.Exts.indexWord32Array# ba (i +# 1#))) (W32# (GHC.Exts.indexWord32Array# ba (i +# 2#))) (W32# (GHC.Exts.indexWord32Array# ba (i +# 3#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord32Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord32Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord32Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord32Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord32X4WithElems (W32# x0) (W32# x1) (W32# x2) (W32# x3) #)
  writeByteArraySIMD# mba i (MkWord32X4WithElems (W32# x0) (W32# x1) (W32# x2) (W32# x3)) s0 = case GHC.Exts.writeWord32Array# mba i x0 s0 of s1 -> case GHC.Exts.writeWord32Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord32Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeWord32Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Word32 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord32OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord32OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord32OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord32OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord32X4WithElems (W32# x0) (W32# x1) (W32# x2) (W32# x3) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord32X4WithElems (W32# x0) (W32# x1) (W32# x2) (W32# x3)) = IO (\s0 -> case GHC.Exts.writeWord32OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeWord32OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord32OffAddr# addr (i +# 2#) x2 s2 of s3 -> (# GHC.Exts.writeWord32OffAddr# addr (i +# 3#) x3 s3, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X4 Word64 = MkWord64X4WithElems !Word64 !Word64 !Word64 !Word64
instance PackX4 X4 Word64 where
  mkX4 = MkWord64X4WithElems
  unpackX4 (MkWord64X4WithElems x0 x1 x2 x3) = (x0, x1, x2, x3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Word64 where
  broadcast !x = MkWord64X4WithElems x x x x
  {-# INLINE broadcast #-}
instance SelectableF X4 Word64 where
  selectF (MkBoolX4 !cond) (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1) (if testBit cond 2 then x2 else y2) (if testBit cond 3 then x3 else y3)
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4, Pick Word64 i0, Pick Word64 i1, Pick Word64 i2, Pick Word64 i3) => UnaryShuffleT [i0, i1, i2, i3] X4 Word64 where
  unaryShuffle (MkWord64X4WithElems x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord64X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8, Pick Word64 i0, Pick Word64 i1, Pick Word64 i2, Pick Word64 i3) => BinaryShuffleT [i0, i1, i2, i3] X4 Word64 where
  binaryShuffle (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkWord64X4WithElems (pick @_ @i0 sources) (pick @_ @i1 sources) (pick @_ @i2 sources) (pick @_ @i3 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X4 Word64 where
  eqF (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = mkX4 (x0 == y0) (x1 == y1) (x2 == y2) (x3 == y3)
  {-# INLINE eqF #-}
instance OrderedF X4 Word64 where
  ltF (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = mkX4 (x0 < y0) (x1 < y1) (x2 < y2) (x3 < y3)
  leF (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = mkX4 (x0 <= y0) (x1 <= y1) (x2 <= y2) (x3 <= y3)
  gtF (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = mkX4 (x0 > y0) (x1 > y1) (x2 > y2) (x3 > y3)
  geF (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = mkX4 (x0 >= y0) (x1 >= y1) (x2 >= y2) (x3 >= y3)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X4 Word64) where
  type MinMaxIsCompatibleWithOrd (X4 Word64) = ()
  min (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (min x0 y0) (min x1 y1) (min x2 y2) (min x3 y3)
  max (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (max x0 y0) (max x1 y1) (max x2 y2) (max x3 y3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X4 Word64 where
  plusF (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (x0 + y0) (x1 + y1) (x2 + y2) (x3 + y3)
  minusF (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (x0 - y0) (x1 - y1) (x2 - y2) (x3 - y3)
  timesF (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (x0 * y0) (x1 * y1) (x2 * y2) (x3 * y3)
  negateF (MkWord64X4WithElems x0 x1 x2 x3) = MkWord64X4WithElems (- x0) (- x1) (- x2) (- x3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X4 Word64) where
  (MkWord64X4WithElems x0 x1 x2 x3) .&. (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (x0 .&. y0) (x1 .&. y1) (x2 .&. y2) (x3 .&. y3)
  (MkWord64X4WithElems x0 x1 x2 x3) .|. (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (x0 .|. y0) (x1 .|. y1) (x2 .|. y2) (x3 .|. y3)
  xor (MkWord64X4WithElems x0 x1 x2 x3) (MkWord64X4WithElems y0 y1 y2 y3) = MkWord64X4WithElems (xor x0 y0) (xor x1 y1) (xor x2 y2) (xor x3 y3)
  complement (MkWord64X4WithElems x0 x1 x2 x3) = MkWord64X4WithElems (complement x0) (complement x1) (complement x2) (complement x3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X4 Word64) where
  shiftL (MkWord64X4WithElems x0 x1 x2 x3) !i = MkWord64X4WithElems (shiftL x0 i) (shiftL x1 i) (shiftL x2 i) (shiftL x3 i)
  unsafeShiftL (MkWord64X4WithElems x0 x1 x2 x3) !i = MkWord64X4WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i) (unsafeShiftL x2 i) (unsafeShiftL x3 i)
  shiftR (MkWord64X4WithElems x0 x1 x2 x3) !i = MkWord64X4WithElems (shiftR x0 i) (shiftR x1 i) (shiftR x2 i) (shiftR x3 i)
  unsafeShiftR (MkWord64X4WithElems x0 x1 x2 x3) !i = MkWord64X4WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i) (unsafeShiftR x2 i) (unsafeShiftR x3 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X4 Word64 where
  enumFromZero = MkWord64X4WithElems 0 1 2 3
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X4 Word64 where
  indexByteArraySIMD# ba i = MkWord64X4WithElems (W64# (GHC.Exts.indexWord64Array# ba i)) (W64# (GHC.Exts.indexWord64Array# ba (i +# 1#))) (W64# (GHC.Exts.indexWord64Array# ba (i +# 2#))) (W64# (GHC.Exts.indexWord64Array# ba (i +# 3#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord64Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord64Array# mba (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord64Array# mba (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord64Array# mba (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord64X4WithElems (W64# x0) (W64# x1) (W64# x2) (W64# x3) #)
  writeByteArraySIMD# mba i (MkWord64X4WithElems (W64# x0) (W64# x1) (W64# x2) (W64# x3)) s0 = case GHC.Exts.writeWord64Array# mba i x0 s0 of s1 -> case GHC.Exts.writeWord64Array# mba (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord64Array# mba (i +# 2#) x2 s2 of s3 -> GHC.Exts.writeWord64Array# mba (i +# 3#) x3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X4 Word64 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord64OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord64OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> case GHC.Exts.readWord64OffAddr# addr (i +# 2#) s2 of (# s3, x2 #) -> case GHC.Exts.readWord64OffAddr# addr (i +# 3#) s3 of (# s4, x3 #) -> (# s4, MkWord64X4WithElems (W64# x0) (W64# x1) (W64# x2) (W64# x3) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord64X4WithElems (W64# x0) (W64# x1) (W64# x2) (W64# x3)) = IO (\s0 -> case GHC.Exts.writeWord64OffAddr# addr i x0 s0 of s1 -> case GHC.Exts.writeWord64OffAddr# addr (i +# 1#) x1 s1 of s2 -> case GHC.Exts.writeWord64OffAddr# addr (i +# 2#) x2 s2 of s3 -> (# GHC.Exts.writeWord64OffAddr# addr (i +# 3#) x3 s3, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
#endif
newtype instance X4 (Sum a) = MkSumX4 (X4 a)
instance PackX4 X4 a => PackX4 X4 (Sum a) where
  mkX4 = coerce (mkX4 @X4 @a)
  unpackX4 = coerce (unpackX4 @X4 @a)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (Sum a) where
  broadcast = coerce (broadcast @X4 @a)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (Sum a) where
  selectF = coerce (selectF @X4 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (Sum a) where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (Sum a) where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X4 (Product a) = MkProductX4 (X4 a)
instance PackX4 X4 a => PackX4 X4 (Product a) where
  mkX4 = coerce (mkX4 @X4 @a)
  unpackX4 = coerce (unpackX4 @X4 @a)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (Product a) where
  broadcast = coerce (broadcast @X4 @a)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (Product a) where
  selectF = coerce (selectF @X4 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (Product a) where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (Product a) where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X4 (Min a) = MkMinX4 (X4 a)
instance PackX4 X4 a => PackX4 X4 (Min a) where
  mkX4 = coerce (mkX4 @X4 @a)
  unpackX4 = coerce (unpackX4 @X4 @a)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (Min a) where
  broadcast = coerce (broadcast @X4 @a)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (Min a) where
  selectF = coerce (selectF @X4 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (Min a) where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (Min a) where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X4 (Max a) = MkMaxX4 (X4 a)
instance PackX4 X4 a => PackX4 X4 (Max a) where
  mkX4 = coerce (mkX4 @X4 @a)
  unpackX4 = coerce (unpackX4 @X4 @a)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (Max a) where
  broadcast = coerce (broadcast @X4 @a)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (Max a) where
  selectF = coerce (selectF @X4 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (Max a) where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (Max a) where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X4 (IEEEMin a) = MkIEEEMinX4 (X4 a)
instance PackX4 X4 a => PackX4 X4 (IEEEMin a) where
  mkX4 = coerce (mkX4 @X4 @a)
  unpackX4 = coerce (unpackX4 @X4 @a)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (IEEEMin a) where
  broadcast = coerce (broadcast @X4 @a)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (IEEEMin a) where
  selectF = coerce (selectF @X4 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (IEEEMin a) where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (IEEEMin a) where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X4 (IEEEMax a) = MkIEEEMaxX4 (X4 a)
instance PackX4 X4 a => PackX4 X4 (IEEEMax a) where
  mkX4 = coerce (mkX4 @X4 @a)
  unpackX4 = coerce (unpackX4 @X4 @a)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (IEEEMax a) where
  broadcast = coerce (broadcast @X4 @a)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (IEEEMax a) where
  selectF = coerce (selectF @X4 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (IEEEMax a) where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (IEEEMax a) where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X4 (MinimumNumber a) = MkMinimumNumberX4 (X4 a)
instance PackX4 X4 a => PackX4 X4 (MinimumNumber a) where
  mkX4 = coerce (mkX4 @X4 @a)
  unpackX4 = coerce (unpackX4 @X4 @a)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (MinimumNumber a) where
  broadcast = coerce (broadcast @X4 @a)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (MinimumNumber a) where
  selectF = coerce (selectF @X4 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (MinimumNumber a) where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (MinimumNumber a) where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X4 (MaximumNumber a) = MkMaximumNumberX4 (X4 a)
instance PackX4 X4 a => PackX4 X4 (MaximumNumber a) where
  mkX4 = coerce (mkX4 @X4 @a)
  unpackX4 = coerce (unpackX4 @X4 @a)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (MaximumNumber a) where
  broadcast = coerce (broadcast @X4 @a)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (MaximumNumber a) where
  selectF = coerce (selectF @X4 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (MaximumNumber a) where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (MaximumNumber a) where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X4 All = MkAllX4 (X4 Bool)
instance PackX4 X4 Bool => PackX4 X4 All where
  mkX4 = coerce (mkX4 @X4 @Bool)
  unpackX4 = coerce (unpackX4 @X4 @Bool)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Bool => Broadcast X4 All where
  broadcast = coerce (broadcast @X4 @Bool)
  {-# INLINE broadcast #-}
instance SelectableF X4 Bool => SelectableF X4 All where
  selectF = coerce (selectF @X4 @Bool)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 Bool => UnaryShuffleT indices X4 All where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @Bool)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 Bool => BinaryShuffleT indices X4 All where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @Bool)
  {-# INLINE binaryShuffle #-}
newtype instance X4 Any = MkAnyX4 (X4 Bool)
instance PackX4 X4 Bool => PackX4 X4 Any where
  mkX4 = coerce (mkX4 @X4 @Bool)
  unpackX4 = coerce (unpackX4 @X4 @Bool)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 Bool => Broadcast X4 Any where
  broadcast = coerce (broadcast @X4 @Bool)
  {-# INLINE broadcast #-}
instance SelectableF X4 Bool => SelectableF X4 Any where
  selectF = coerce (selectF @X4 @Bool)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 Bool => UnaryShuffleT indices X4 Any where
  unaryShuffle = coerce (unaryShuffle @indices @X4 @Bool)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 Bool => BinaryShuffleT indices X4 Any where
  binaryShuffle = coerce (binaryShuffle @indices @X4 @Bool)
  {-# INLINE binaryShuffle #-}
instance (Num a, NumF X4 a) => Semigroup (X4 (Sum a)) where
  (<>) = coerce ((+) @(X4 a))
  {-# INLINE (<>) #-}
instance (Num a, NumF X4 a) => Monoid (X4 (Sum a)) where
  mempty = MkSumX4 (fromIntegerF 0)
  {-# INLINE mempty #-}
instance (Num a, NumF X4 a) => Semigroup (X4 (Product a)) where
  (<>) = coerce ((*) @(X4 a))
  {-# INLINE (<>) #-}
instance (Num a, NumF X4 a) => Monoid (X4 (Product a)) where
  mempty = MkProductX4 (fromIntegerF 1)
  {-# INLINE mempty #-}
instance (MinMax (X4 a), MinMaxIsCompatibleWithOrd a) => Semigroup (X4 (Min a)) where
  (<>) = coerce (min @(X4 a))
  {-# INLINE (<>) #-}
instance (Bounded a, MinMax (X4 a), MinMaxIsCompatibleWithOrd a, Broadcast X4 a) => Monoid (X4 (Min a)) where
  mempty = MkMinX4 (broadcast maxBound)
  {-# INLINE mempty #-}
instance (MinMax (X4 a), MinMaxIsCompatibleWithOrd a) => Semigroup (X4 (Max a)) where
  (<>) = coerce (max @(X4 a))
  {-# INLINE (<>) #-}
instance (Bounded a, MinMax (X4 a), MinMaxIsCompatibleWithOrd a, Broadcast X4 a) => Monoid (X4 (Max a)) where
  mempty = MkMaxX4 (broadcast minBound)
  {-# INLINE mempty #-}
instance MinMax (X4 a) => Semigroup (X4 (IEEEMin a)) where
  (<>) = coerce (min @(X4 a))
  {-# INLINE (<>) #-}
instance MinMax (X4 a) => Semigroup (X4 (IEEEMax a)) where
  (<>) = coerce (max @(X4 a))
  {-# INLINE (<>) #-}
instance MinMax (X4 a) => Semigroup (X4 (MinimumNumber a)) where
  (<>) = coerce (minimumNumber @(X4 a))
  {-# INLINE (<>) #-}
instance MinMax (X4 a) => Semigroup (X4 (MaximumNumber a)) where
  (<>) = coerce (maximumNumber @(X4 a))
  {-# INLINE (<>) #-}
instance Semigroup (X4 All) where
  (<>) = coerce ((B..&.) @(X4 Bool))
  {-# INLINE (<>) #-}
instance Monoid (X4 All) where
  mempty = MkAllX4 (broadcast True)
  {-# INLINE mempty #-}
instance Semigroup (X4 Any) where
  (<>) = coerce ((B..|.) @(X4 Bool))
  {-# INLINE (<>) #-}
instance Monoid (X4 Any) where
  mempty = MkAnyX4 (broadcast False)
  {-# INLINE mempty #-}
data instance X4 (Complex a) = MkComplexX4 !(X4 a) !(X4 a)
instance PackX4 X4 a => PackX4 X4 (Complex a) where
  mkX4 (x0 :+ y0) (x1 :+ y1) (x2 :+ y2) (x3 :+ y3) = MkComplexX4 (mkX4 x0 x1 x2 x3) (mkX4 y0 y1 y2 y3)
  unpackX4 (MkComplexX4 s t) = case unpackX4 s of (x0, x1, x2, x3) -> case unpackX4 t of (y0, y1, y2, y3) -> (x0 :+ y0, x1 :+ y1, x2 :+ y2, x3 :+ y3)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 a => Broadcast X4 (Complex a) where
  broadcast (x :+ y) = MkComplexX4 (broadcast x) (broadcast y)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (Complex a) where
  selectF !cond (MkComplexX4 x y) (MkComplexX4 x' y') = MkComplexX4 (selectF cond x x') (selectF cond y y')
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X4 a => UnaryShuffleT indices X4 (Complex a) where
  unaryShuffle (MkComplexX4 x y) = MkComplexX4 (unaryShuffle @indices x) (unaryShuffle @indices y)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X4 a => BinaryShuffleT indices X4 (Complex a) where
  binaryShuffle (MkComplexX4 x y) (MkComplexX4 u v) = MkComplexX4 (binaryShuffle @indices x u) (binaryShuffle @indices y v)
  {-# INLINE binaryShuffle #-}
data instance X4 (Maybe a) = MkMaybeX4 !(X4 Bool) !(X4 a)
instance (Default a, PackX4 X4 a) => PackX4 X4 (Maybe a) where
  mkX4 x0 x1 x2 x3 = MkMaybeX4 (mkX4 (isJust x0) (isJust x1) (isJust x2) (isJust x3)) (mkX4 (fromMaybe def x0) (fromMaybe def x1) (fromMaybe def x2) (fromMaybe def x3))
  unpackX4 (MkMaybeX4 x y) = case unpackX4 x of (x0, x1, x2, x3) -> case unpackX4 y of (y0, y1, y2, y3) -> (if x0 then Just y0 else Nothing, if x1 then Just y1 else Nothing, if x2 then Just y2 else Nothing, if x3 then Just y3 else Nothing)
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance (Default a, Broadcast X4 a) => Broadcast X4 (Maybe a) where
  broadcast (Just x) = MkMaybeX4 (broadcast True) (broadcast x)
  broadcast Nothing = MkMaybeX4 (broadcast False) (broadcast def)
  {-# INLINE broadcast #-}
instance SelectableF X4 a => SelectableF X4 (Maybe a) where
  selectF !cond (MkMaybeX4 x y) (MkMaybeX4 x' y') = MkMaybeX4 (selectF cond x x') (selectF cond y y')
  {-# INLINE selectF #-}
instance (UnaryShuffleT indices X4 Bool, UnaryShuffleT indices X4 a) => UnaryShuffleT indices X4 (Maybe a) where
  unaryShuffle (MkMaybeX4 x y) = MkMaybeX4 (unaryShuffle @indices x) (unaryShuffle @indices y)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X4 Bool, BinaryShuffleT indices X4 a) => BinaryShuffleT indices X4 (Maybe a) where
  binaryShuffle (MkMaybeX4 x y) (MkMaybeX4 u v) = MkMaybeX4 (binaryShuffle @indices x u) (binaryShuffle @indices y v)
  {-# INLINE binaryShuffle #-}
data instance X4 () = MkUnitX4
instance PackX4 X4 () where
  mkX4 _ _ _ _ = MkUnitX4
  unpackX4 MkUnitX4 = ((), (), (), ())
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance Broadcast X4 () where
  broadcast _ = MkUnitX4
  {-# INLINE broadcast #-}
instance SelectableF X4 () where
  selectF _ _ _ = MkUnitX4
  {-# INLINE selectF #-}
instance EquatableF X4 () where
  eqF _ _ = broadcast True
  neF _ _ = broadcast False
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (i0 < 4, i1 < 4, i2 < 4, i3 < 4) => UnaryShuffleT '[i0, i1, i2, i3] X4 () where
  unaryShuffle _ = MkUnitX4
  {-# INLINE unaryShuffle #-}
instance (i0 < 8, i1 < 8, i2 < 8, i3 < 8) => BinaryShuffleT '[i0, i1, i2, i3] X4 () where
  binaryShuffle _ _ = MkUnitX4
  {-# INLINE binaryShuffle #-}
instance Semigroup (X4()) where
  _ <> _ = MkUnitX4
  {-# INLINE (<>) #-}
instance Monoid (X4()) where
  mempty = MkUnitX4
  {-# INLINE mempty #-}
data instance X4 (a0, a1) = MkTuple2X4 !(X4 a0) !(X4 a1)
instance (PackX4 X4 a0, PackX4 X4 a1) => PackX4 X4 (a0, a1) where
  mkX4 (x0_0, x0_1) (x1_0, x1_1) (x2_0, x2_1) (x3_0, x3_1) = MkTuple2X4 (mkX4 x0_0 x1_0 x2_0 x3_0) (mkX4 x0_1 x1_1 x2_1 x3_1)
  unpackX4 (MkTuple2X4 v0 v1) = case unpackX4 v0 of (x0_0, x1_0, x2_0, x3_0) -> case unpackX4 v1 of (x0_1, x1_1, x2_1, x3_1) -> ((x0_0, x0_1), (x1_0, x1_1), (x2_0, x2_1), (x3_0, x3_1))
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance (Broadcast X4 a0, Broadcast X4 a1) => Broadcast X4 (a0, a1) where
  broadcast (x0, x1) = MkTuple2X4 (broadcast x0) (broadcast x1)
  {-# INLINE broadcast #-}
instance (SelectableF X4 a0, SelectableF X4 a1) => SelectableF X4 (a0, a1) where
  selectF !cond (MkTuple2X4 x0 x1) (MkTuple2X4 y0 y1) = MkTuple2X4 (selectF cond x0 y0) (selectF cond x1 y1)
  {-# INLINE selectF #-}
instance (EquatableF X4 a0, EquatableF X4 a1) => EquatableF X4 (a0, a1) where
  eqF (MkTuple2X4 x0 x1) (MkTuple2X4 y0 y1) = eqF x0 y0 B..&. eqF x1 y1
  neF (MkTuple2X4 x0 x1) (MkTuple2X4 y0 y1) = neF x0 y0 B..|. neF x1 y1
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X4 a0, UnaryShuffleT indices X4 a1) => UnaryShuffleT indices X4 (a0, a1) where
  unaryShuffle (MkTuple2X4 x0 x1) = MkTuple2X4 (unaryShuffle @indices x0) (unaryShuffle @indices x1)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X4 a0, BinaryShuffleT indices X4 a1) => BinaryShuffleT indices X4 (a0, a1) where
  binaryShuffle (MkTuple2X4 x0 x1) (MkTuple2X4 y0 y1) = MkTuple2X4 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X4 a0), Semigroup (X4 a1)) => Semigroup (X4 (a0, a1)) where
  MkTuple2X4 x0 x1 <> MkTuple2X4 y0 y1 = MkTuple2X4 (x0 <> y0) (x1 <> y1)
  {-# INLINE (<>) #-}
instance (Monoid (X4 a0), Monoid (X4 a1)) => Monoid (X4 (a0, a1)) where
  mempty = MkTuple2X4 mempty mempty
  {-# INLINE mempty #-}
data instance X4 (a0, a1, a2) = MkTuple3X4 !(X4 a0) !(X4 a1) !(X4 a2)
instance (PackX4 X4 a0, PackX4 X4 a1, PackX4 X4 a2) => PackX4 X4 (a0, a1, a2) where
  mkX4 (x0_0, x0_1, x0_2) (x1_0, x1_1, x1_2) (x2_0, x2_1, x2_2) (x3_0, x3_1, x3_2) = MkTuple3X4 (mkX4 x0_0 x1_0 x2_0 x3_0) (mkX4 x0_1 x1_1 x2_1 x3_1) (mkX4 x0_2 x1_2 x2_2 x3_2)
  unpackX4 (MkTuple3X4 v0 v1 v2) = case unpackX4 v0 of (x0_0, x1_0, x2_0, x3_0) -> case unpackX4 v1 of (x0_1, x1_1, x2_1, x3_1) -> case unpackX4 v2 of (x0_2, x1_2, x2_2, x3_2) -> ((x0_0, x0_1, x0_2), (x1_0, x1_1, x1_2), (x2_0, x2_1, x2_2), (x3_0, x3_1, x3_2))
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance (Broadcast X4 a0, Broadcast X4 a1, Broadcast X4 a2) => Broadcast X4 (a0, a1, a2) where
  broadcast (x0, x1, x2) = MkTuple3X4 (broadcast x0) (broadcast x1) (broadcast x2)
  {-# INLINE broadcast #-}
instance (SelectableF X4 a0, SelectableF X4 a1, SelectableF X4 a2) => SelectableF X4 (a0, a1, a2) where
  selectF !cond (MkTuple3X4 x0 x1 x2) (MkTuple3X4 y0 y1 y2) = MkTuple3X4 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2)
  {-# INLINE selectF #-}
instance (EquatableF X4 a0, EquatableF X4 a1, EquatableF X4 a2) => EquatableF X4 (a0, a1, a2) where
  eqF (MkTuple3X4 x0 x1 x2) (MkTuple3X4 y0 y1 y2) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2
  neF (MkTuple3X4 x0 x1 x2) (MkTuple3X4 y0 y1 y2) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X4 a0, UnaryShuffleT indices X4 a1, UnaryShuffleT indices X4 a2) => UnaryShuffleT indices X4 (a0, a1, a2) where
  unaryShuffle (MkTuple3X4 x0 x1 x2) = MkTuple3X4 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X4 a0, BinaryShuffleT indices X4 a1, BinaryShuffleT indices X4 a2) => BinaryShuffleT indices X4 (a0, a1, a2) where
  binaryShuffle (MkTuple3X4 x0 x1 x2) (MkTuple3X4 y0 y1 y2) = MkTuple3X4 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X4 a0), Semigroup (X4 a1), Semigroup (X4 a2)) => Semigroup (X4 (a0, a1, a2)) where
  MkTuple3X4 x0 x1 x2 <> MkTuple3X4 y0 y1 y2 = MkTuple3X4 (x0 <> y0) (x1 <> y1) (x2 <> y2)
  {-# INLINE (<>) #-}
instance (Monoid (X4 a0), Monoid (X4 a1), Monoid (X4 a2)) => Monoid (X4 (a0, a1, a2)) where
  mempty = MkTuple3X4 mempty mempty mempty
  {-# INLINE mempty #-}
data instance X4 (a0, a1, a2, a3) = MkTuple4X4 !(X4 a0) !(X4 a1) !(X4 a2) !(X4 a3)
instance (PackX4 X4 a0, PackX4 X4 a1, PackX4 X4 a2, PackX4 X4 a3) => PackX4 X4 (a0, a1, a2, a3) where
  mkX4 (x0_0, x0_1, x0_2, x0_3) (x1_0, x1_1, x1_2, x1_3) (x2_0, x2_1, x2_2, x2_3) (x3_0, x3_1, x3_2, x3_3) = MkTuple4X4 (mkX4 x0_0 x1_0 x2_0 x3_0) (mkX4 x0_1 x1_1 x2_1 x3_1) (mkX4 x0_2 x1_2 x2_2 x3_2) (mkX4 x0_3 x1_3 x2_3 x3_3)
  unpackX4 (MkTuple4X4 v0 v1 v2 v3) = case unpackX4 v0 of (x0_0, x1_0, x2_0, x3_0) -> case unpackX4 v1 of (x0_1, x1_1, x2_1, x3_1) -> case unpackX4 v2 of (x0_2, x1_2, x2_2, x3_2) -> case unpackX4 v3 of (x0_3, x1_3, x2_3, x3_3) -> ((x0_0, x0_1, x0_2, x0_3), (x1_0, x1_1, x1_2, x1_3), (x2_0, x2_1, x2_2, x2_3), (x3_0, x3_1, x3_2, x3_3))
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance (Broadcast X4 a0, Broadcast X4 a1, Broadcast X4 a2, Broadcast X4 a3) => Broadcast X4 (a0, a1, a2, a3) where
  broadcast (x0, x1, x2, x3) = MkTuple4X4 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3)
  {-# INLINE broadcast #-}
instance (SelectableF X4 a0, SelectableF X4 a1, SelectableF X4 a2, SelectableF X4 a3) => SelectableF X4 (a0, a1, a2, a3) where
  selectF !cond (MkTuple4X4 x0 x1 x2 x3) (MkTuple4X4 y0 y1 y2 y3) = MkTuple4X4 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3)
  {-# INLINE selectF #-}
instance (EquatableF X4 a0, EquatableF X4 a1, EquatableF X4 a2, EquatableF X4 a3) => EquatableF X4 (a0, a1, a2, a3) where
  eqF (MkTuple4X4 x0 x1 x2 x3) (MkTuple4X4 y0 y1 y2 y3) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3
  neF (MkTuple4X4 x0 x1 x2 x3) (MkTuple4X4 y0 y1 y2 y3) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X4 a0, UnaryShuffleT indices X4 a1, UnaryShuffleT indices X4 a2, UnaryShuffleT indices X4 a3) => UnaryShuffleT indices X4 (a0, a1, a2, a3) where
  unaryShuffle (MkTuple4X4 x0 x1 x2 x3) = MkTuple4X4 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X4 a0, BinaryShuffleT indices X4 a1, BinaryShuffleT indices X4 a2, BinaryShuffleT indices X4 a3) => BinaryShuffleT indices X4 (a0, a1, a2, a3) where
  binaryShuffle (MkTuple4X4 x0 x1 x2 x3) (MkTuple4X4 y0 y1 y2 y3) = MkTuple4X4 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X4 a0), Semigroup (X4 a1), Semigroup (X4 a2), Semigroup (X4 a3)) => Semigroup (X4 (a0, a1, a2, a3)) where
  MkTuple4X4 x0 x1 x2 x3 <> MkTuple4X4 y0 y1 y2 y3 = MkTuple4X4 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3)
  {-# INLINE (<>) #-}
instance (Monoid (X4 a0), Monoid (X4 a1), Monoid (X4 a2), Monoid (X4 a3)) => Monoid (X4 (a0, a1, a2, a3)) where
  mempty = MkTuple4X4 mempty mempty mempty mempty
  {-# INLINE mempty #-}
data instance X4 (a0, a1, a2, a3, a4) = MkTuple5X4 !(X4 a0) !(X4 a1) !(X4 a2) !(X4 a3) !(X4 a4)
instance (PackX4 X4 a0, PackX4 X4 a1, PackX4 X4 a2, PackX4 X4 a3, PackX4 X4 a4) => PackX4 X4 (a0, a1, a2, a3, a4) where
  mkX4 (x0_0, x0_1, x0_2, x0_3, x0_4) (x1_0, x1_1, x1_2, x1_3, x1_4) (x2_0, x2_1, x2_2, x2_3, x2_4) (x3_0, x3_1, x3_2, x3_3, x3_4) = MkTuple5X4 (mkX4 x0_0 x1_0 x2_0 x3_0) (mkX4 x0_1 x1_1 x2_1 x3_1) (mkX4 x0_2 x1_2 x2_2 x3_2) (mkX4 x0_3 x1_3 x2_3 x3_3) (mkX4 x0_4 x1_4 x2_4 x3_4)
  unpackX4 (MkTuple5X4 v0 v1 v2 v3 v4) = case unpackX4 v0 of (x0_0, x1_0, x2_0, x3_0) -> case unpackX4 v1 of (x0_1, x1_1, x2_1, x3_1) -> case unpackX4 v2 of (x0_2, x1_2, x2_2, x3_2) -> case unpackX4 v3 of (x0_3, x1_3, x2_3, x3_3) -> case unpackX4 v4 of (x0_4, x1_4, x2_4, x3_4) -> ((x0_0, x0_1, x0_2, x0_3, x0_4), (x1_0, x1_1, x1_2, x1_3, x1_4), (x2_0, x2_1, x2_2, x2_3, x2_4), (x3_0, x3_1, x3_2, x3_3, x3_4))
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance (Broadcast X4 a0, Broadcast X4 a1, Broadcast X4 a2, Broadcast X4 a3, Broadcast X4 a4) => Broadcast X4 (a0, a1, a2, a3, a4) where
  broadcast (x0, x1, x2, x3, x4) = MkTuple5X4 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3) (broadcast x4)
  {-# INLINE broadcast #-}
instance (SelectableF X4 a0, SelectableF X4 a1, SelectableF X4 a2, SelectableF X4 a3, SelectableF X4 a4) => SelectableF X4 (a0, a1, a2, a3, a4) where
  selectF !cond (MkTuple5X4 x0 x1 x2 x3 x4) (MkTuple5X4 y0 y1 y2 y3 y4) = MkTuple5X4 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3) (selectF cond x4 y4)
  {-# INLINE selectF #-}
instance (EquatableF X4 a0, EquatableF X4 a1, EquatableF X4 a2, EquatableF X4 a3, EquatableF X4 a4) => EquatableF X4 (a0, a1, a2, a3, a4) where
  eqF (MkTuple5X4 x0 x1 x2 x3 x4) (MkTuple5X4 y0 y1 y2 y3 y4) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3 B..&. eqF x4 y4
  neF (MkTuple5X4 x0 x1 x2 x3 x4) (MkTuple5X4 y0 y1 y2 y3 y4) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3 B..|. neF x4 y4
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X4 a0, UnaryShuffleT indices X4 a1, UnaryShuffleT indices X4 a2, UnaryShuffleT indices X4 a3, UnaryShuffleT indices X4 a4) => UnaryShuffleT indices X4 (a0, a1, a2, a3, a4) where
  unaryShuffle (MkTuple5X4 x0 x1 x2 x3 x4) = MkTuple5X4 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3) (unaryShuffle @indices x4)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X4 a0, BinaryShuffleT indices X4 a1, BinaryShuffleT indices X4 a2, BinaryShuffleT indices X4 a3, BinaryShuffleT indices X4 a4) => BinaryShuffleT indices X4 (a0, a1, a2, a3, a4) where
  binaryShuffle (MkTuple5X4 x0 x1 x2 x3 x4) (MkTuple5X4 y0 y1 y2 y3 y4) = MkTuple5X4 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3) (binaryShuffle @indices x4 y4)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X4 a0), Semigroup (X4 a1), Semigroup (X4 a2), Semigroup (X4 a3), Semigroup (X4 a4)) => Semigroup (X4 (a0, a1, a2, a3, a4)) where
  MkTuple5X4 x0 x1 x2 x3 x4 <> MkTuple5X4 y0 y1 y2 y3 y4 = MkTuple5X4 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3) (x4 <> y4)
  {-# INLINE (<>) #-}
instance (Monoid (X4 a0), Monoid (X4 a1), Monoid (X4 a2), Monoid (X4 a3), Monoid (X4 a4)) => Monoid (X4 (a0, a1, a2, a3, a4)) where
  mempty = MkTuple5X4 mempty mempty mempty mempty mempty
  {-# INLINE mempty #-}
data instance X4 (a0, a1, a2, a3, a4, a5) = MkTuple6X4 !(X4 a0) !(X4 a1) !(X4 a2) !(X4 a3) !(X4 a4) !(X4 a5)
instance (PackX4 X4 a0, PackX4 X4 a1, PackX4 X4 a2, PackX4 X4 a3, PackX4 X4 a4, PackX4 X4 a5) => PackX4 X4 (a0, a1, a2, a3, a4, a5) where
  mkX4 (x0_0, x0_1, x0_2, x0_3, x0_4, x0_5) (x1_0, x1_1, x1_2, x1_3, x1_4, x1_5) (x2_0, x2_1, x2_2, x2_3, x2_4, x2_5) (x3_0, x3_1, x3_2, x3_3, x3_4, x3_5) = MkTuple6X4 (mkX4 x0_0 x1_0 x2_0 x3_0) (mkX4 x0_1 x1_1 x2_1 x3_1) (mkX4 x0_2 x1_2 x2_2 x3_2) (mkX4 x0_3 x1_3 x2_3 x3_3) (mkX4 x0_4 x1_4 x2_4 x3_4) (mkX4 x0_5 x1_5 x2_5 x3_5)
  unpackX4 (MkTuple6X4 v0 v1 v2 v3 v4 v5) = case unpackX4 v0 of (x0_0, x1_0, x2_0, x3_0) -> case unpackX4 v1 of (x0_1, x1_1, x2_1, x3_1) -> case unpackX4 v2 of (x0_2, x1_2, x2_2, x3_2) -> case unpackX4 v3 of (x0_3, x1_3, x2_3, x3_3) -> case unpackX4 v4 of (x0_4, x1_4, x2_4, x3_4) -> case unpackX4 v5 of (x0_5, x1_5, x2_5, x3_5) -> ((x0_0, x0_1, x0_2, x0_3, x0_4, x0_5), (x1_0, x1_1, x1_2, x1_3, x1_4, x1_5), (x2_0, x2_1, x2_2, x2_3, x2_4, x2_5), (x3_0, x3_1, x3_2, x3_3, x3_4, x3_5))
  {-# INLINE mkX4 #-}
  {-# INLINE unpackX4 #-}
instance (Broadcast X4 a0, Broadcast X4 a1, Broadcast X4 a2, Broadcast X4 a3, Broadcast X4 a4, Broadcast X4 a5) => Broadcast X4 (a0, a1, a2, a3, a4, a5) where
  broadcast (x0, x1, x2, x3, x4, x5) = MkTuple6X4 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3) (broadcast x4) (broadcast x5)
  {-# INLINE broadcast #-}
instance (SelectableF X4 a0, SelectableF X4 a1, SelectableF X4 a2, SelectableF X4 a3, SelectableF X4 a4, SelectableF X4 a5) => SelectableF X4 (a0, a1, a2, a3, a4, a5) where
  selectF !cond (MkTuple6X4 x0 x1 x2 x3 x4 x5) (MkTuple6X4 y0 y1 y2 y3 y4 y5) = MkTuple6X4 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3) (selectF cond x4 y4) (selectF cond x5 y5)
  {-# INLINE selectF #-}
instance (EquatableF X4 a0, EquatableF X4 a1, EquatableF X4 a2, EquatableF X4 a3, EquatableF X4 a4, EquatableF X4 a5) => EquatableF X4 (a0, a1, a2, a3, a4, a5) where
  eqF (MkTuple6X4 x0 x1 x2 x3 x4 x5) (MkTuple6X4 y0 y1 y2 y3 y4 y5) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3 B..&. eqF x4 y4 B..&. eqF x5 y5
  neF (MkTuple6X4 x0 x1 x2 x3 x4 x5) (MkTuple6X4 y0 y1 y2 y3 y4 y5) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3 B..|. neF x4 y4 B..|. neF x5 y5
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X4 a0, UnaryShuffleT indices X4 a1, UnaryShuffleT indices X4 a2, UnaryShuffleT indices X4 a3, UnaryShuffleT indices X4 a4, UnaryShuffleT indices X4 a5) => UnaryShuffleT indices X4 (a0, a1, a2, a3, a4, a5) where
  unaryShuffle (MkTuple6X4 x0 x1 x2 x3 x4 x5) = MkTuple6X4 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3) (unaryShuffle @indices x4) (unaryShuffle @indices x5)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X4 a0, BinaryShuffleT indices X4 a1, BinaryShuffleT indices X4 a2, BinaryShuffleT indices X4 a3, BinaryShuffleT indices X4 a4, BinaryShuffleT indices X4 a5) => BinaryShuffleT indices X4 (a0, a1, a2, a3, a4, a5) where
  binaryShuffle (MkTuple6X4 x0 x1 x2 x3 x4 x5) (MkTuple6X4 y0 y1 y2 y3 y4 y5) = MkTuple6X4 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3) (binaryShuffle @indices x4 y4) (binaryShuffle @indices x5 y5)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X4 a0), Semigroup (X4 a1), Semigroup (X4 a2), Semigroup (X4 a3), Semigroup (X4 a4), Semigroup (X4 a5)) => Semigroup (X4 (a0, a1, a2, a3, a4, a5)) where
  MkTuple6X4 x0 x1 x2 x3 x4 x5 <> MkTuple6X4 y0 y1 y2 y3 y4 y5 = MkTuple6X4 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3) (x4 <> y4) (x5 <> y5)
  {-# INLINE (<>) #-}
instance (Monoid (X4 a0), Monoid (X4 a1), Monoid (X4 a2), Monoid (X4 a3), Monoid (X4 a4), Monoid (X4 a5)) => Monoid (X4 (a0, a1, a2, a3, a4, a5)) where
  mempty = MkTuple6X4 mempty mempty mempty mempty mempty mempty
  {-# INLINE mempty #-}
instance (PackX4 X4 a, PackX4 X4 b) => LiftSIMD X4 a b where
  liftSIMD f !v = case unpackX4 v of (x0, x1, x2, x3) -> mkX4 (f x0) (f x1) (f x2) (f x3)
  {-# INLINE liftSIMD #-}
instance (PackX4 X4 a, PackX4 X4 b, PackX4 X4 c) => LiftSIMD2 X4 a b c where
  liftSIMD2 f !u !v = case unpackX4 u of (x0, x1, x2, x3) -> case unpackX4 v of (y0, y1, y2, y3) -> mkX4 (f x0 y0) (f x1 y1) (f x2 y2) (f x3 y3)
  {-# INLINE liftSIMD2 #-}
instance LiftConstructor X4 where
  mkTuple2 = MkTuple2X4
  mkTuple3 = MkTuple3X4
  mkTuple4 = MkTuple4X4
  mkTuple5 = MkTuple5X4
  mkTuple6 = MkTuple6X4
  deconstructTuple2 (MkTuple2X4 v0 v1) = (v0, v1)
  deconstructTuple3 (MkTuple3X4 v0 v1 v2) = (v0, v1, v2)
  deconstructTuple4 (MkTuple4X4 v0 v1 v2 v3) = (v0, v1, v2, v3)
  deconstructTuple5 (MkTuple5X4 v0 v1 v2 v3 v4) = (v0, v1, v2, v3, v4)
  deconstructTuple6 (MkTuple6X4 v0 v1 v2 v3 v4 v5) = (v0, v1, v2, v3, v4, v5)
  mkSum = coerce
  getSum' = coerce
  mkProduct = coerce
  getProduct' = coerce
  mkMin = coerce
  getMin' = coerce
  mkMax = coerce
  getMax' = coerce
  mkIEEEMin = coerce
  getIEEEMin' = coerce
  mkIEEEMax = coerce
  getIEEEMax' = coerce
  mkMinimumNumber = coerce
  getMinimumNumber' = coerce
  mkMaximumNumber = coerce
  getMaximumNumber' = coerce
  mkAll = coerce
  getAll' = coerce
  mkAny = coerce
  getAny' = coerce
  mkComplex = MkComplexX4
  deconstructComplex (MkComplexX4 x y) = (x, y)
  {-# INLINE mkTuple2 #-}
  {-# INLINE mkTuple3 #-}
  {-# INLINE mkTuple4 #-}
  {-# INLINE mkTuple5 #-}
  {-# INLINE mkTuple6 #-}
  {-# INLINE deconstructTuple2 #-}
  {-# INLINE deconstructTuple3 #-}
  {-# INLINE deconstructTuple4 #-}
  {-# INLINE deconstructTuple5 #-}
  {-# INLINE deconstructTuple6 #-}
  {-# INLINE mkSum #-}
  {-# INLINE getSum' #-}
  {-# INLINE mkProduct #-}
  {-# INLINE getProduct' #-}
  {-# INLINE mkMin #-}
  {-# INLINE getMin' #-}
  {-# INLINE mkMax #-}
  {-# INLINE getMax' #-}
  {-# INLINE mkIEEEMin #-}
  {-# INLINE getIEEEMin' #-}
  {-# INLINE mkIEEEMax #-}
  {-# INLINE getIEEEMax' #-}
  {-# INLINE mkMinimumNumber #-}
  {-# INLINE getMinimumNumber' #-}
  {-# INLINE mkMaximumNumber #-}
  {-# INLINE getMaximumNumber' #-}
  {-# INLINE mkAll #-}
  {-# INLINE getAll' #-}
  {-# INLINE mkAny #-}
  {-# INLINE getAny' #-}
  {-# INLINE mkComplex #-}
  {-# INLINE deconstructComplex #-}
instance (Broadcast X4 a, SelectableF X4 a) => LiftMaybe X4 a where
  mkMaybe = MkMaybeX4
  mkJust = MkMaybeX4 (broadcast True)
  isJust' (MkMaybeX4 x _) = x
  fromJust' (MkMaybeX4 _ y) = y
  fromMaybe' x (MkMaybeX4 y z) = selectF y z x
  maybe' d f (MkMaybeX4 x y) = select x (f y) d
  fmapMaybe f (MkMaybeX4 x y) = MkMaybeX4 x (f y)
  lift2Maybe f (MkMaybeX4 x y) (MkMaybeX4 u v) = MkMaybeX4 (x B..&. u) (f y v)
  bindMaybe (MkMaybeX4 x y) f = case f y of MkMaybeX4 u v -> MkMaybeX4 (x B..&. u) v
  joinMaybe (MkMaybeX4 x (MkMaybeX4 y z)) = MkMaybeX4 (x B..&. y) z
  {-# INLINE mkMaybe #-}
  {-# INLINE mkJust #-}
  {-# INLINE isJust' #-}
  {-# INLINE fromJust' #-}
  {-# INLINE fromMaybe' #-}
  {-# INLINE maybe' #-}
  {-# INLINE fmapMaybe #-}
  {-# INLINE lift2Maybe #-}
  {-# INLINE bindMaybe #-}
  {-# INLINE joinMaybe #-}
deriving via WrappedMulti X4 a instance SelectableF X4 a => Selectable (X4 a)
deriving via WrappedMulti X4 a instance NumF X4 a => Num (X4 a)
deriving via WrappedMulti X4 a instance FractionalF X4 a => Fractional (X4 a)
deriving via WrappedMulti X4 a instance FloatingF X4 a => Floating (X4 a)
