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
module Data.Simdy.Internal.VL256.X64 where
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
import           Data.Simdy.Internal.VL256.Prim
import           Data.Simdy.Internal.VL128.PrimExtra
import           Data.Simdy.Internal.VL256.PrimExtra
import qualified GHC.Exts
import           GHC.Exts (Ptr (..), Float (..), Double (..), coerce, (+#), IsList (..), Word8#, Word16#, Word32#, Word64#)
import           GHC.Int
import           GHC.IO
import           GHC.TypeError (Unsatisfiable, ErrorMessage (Text))
import           GHC.Word
import           Prelude hiding (not, (&&), (||), (==), (<), (<=), (>), (>=), min, max)
import qualified Prelude
-- | @'X64' a@ is a fixed-length vector of length 64.
--
-- Conceptually, @data 'X64' a = 'MkX64' !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a !a@.
--
-- You can access the elements by 'mkX64', 'packX64' and 'unpackX64'.
data family X64 a
instance KnownSIMDLength X64 where
  type SIMDLength X64 = 64
  simdLength = 64
  {-# INLINE simdLength #-}
newtype instance X64 Bool = MkBoolX64 Word64
type instance Mask (X64 a) = X64 Bool
instance MaskIsLiftedBool X64 a
instance Boolean (X64 Bool) where
  (MkBoolX64 x) .&. (MkBoolX64 y) = MkBoolX64 (x .&. y)
  (MkBoolX64 x) .|. (MkBoolX64 y) = MkBoolX64 (x .|. y)
  xor (MkBoolX64 x) (MkBoolX64 y) = MkBoolX64 (xor x y)
  complement (MkBoolX64 x) = MkBoolX64 (0xffffffffffffffff - x)
deriving via WrappedMulti X64 a instance EquatableF X64 a => Equatable (X64 a)
deriving via WrappedMulti X64 a instance OrderedF X64 a => Ordered (X64 a)
instance PackX64 X64 a => IsList (X64 a) where
  type Item (X64 a) = a
  toList = toListX64
  fromList = fromListX64
  {-# INLINE toList #-}
  {-# INLINE fromList #-}
instance PackX64 X64 Bool where
  mkX64 !x0 !x1 !x2 !x3 !x4 !x5 !x6 !x7 !x8 !x9 !x10 !x11 !x12 !x13 !x14 !x15 !x16 !x17 !x18 !x19 !x20 !x21 !x22 !x23 !x24 !x25 !x26 !x27 !x28 !x29 !x30 !x31 !x32 !x33 !x34 !x35 !x36 !x37 !x38 !x39 !x40 !x41 !x42 !x43 !x44 !x45 !x46 !x47 !x48 !x49 !x50 !x51 !x52 !x53 !x54 !x55 !x56 !x57 !x58 !x59 !x60 !x61 !x62 !x63 = MkBoolX64 ((if x0 then 0x1 else 0) .|. (if x1 then 0x2 else 0) .|. (if x2 then 0x4 else 0) .|. (if x3 then 0x8 else 0) .|. (if x4 then 0x10 else 0) .|. (if x5 then 0x20 else 0) .|. (if x6 then 0x40 else 0) .|. (if x7 then 0x80 else 0) .|. (if x8 then 0x100 else 0) .|. (if x9 then 0x200 else 0) .|. (if x10 then 0x400 else 0) .|. (if x11 then 0x800 else 0) .|. (if x12 then 0x1000 else 0) .|. (if x13 then 0x2000 else 0) .|. (if x14 then 0x4000 else 0) .|. (if x15 then 0x8000 else 0) .|. (if x16 then 0x10000 else 0) .|. (if x17 then 0x20000 else 0) .|. (if x18 then 0x40000 else 0) .|. (if x19 then 0x80000 else 0) .|. (if x20 then 0x100000 else 0) .|. (if x21 then 0x200000 else 0) .|. (if x22 then 0x400000 else 0) .|. (if x23 then 0x800000 else 0) .|. (if x24 then 0x1000000 else 0) .|. (if x25 then 0x2000000 else 0) .|. (if x26 then 0x4000000 else 0) .|. (if x27 then 0x8000000 else 0) .|. (if x28 then 0x10000000 else 0) .|. (if x29 then 0x20000000 else 0) .|. (if x30 then 0x40000000 else 0) .|. (if x31 then 0x80000000 else 0) .|. (if x32 then 0x100000000 else 0) .|. (if x33 then 0x200000000 else 0) .|. (if x34 then 0x400000000 else 0) .|. (if x35 then 0x800000000 else 0) .|. (if x36 then 0x1000000000 else 0) .|. (if x37 then 0x2000000000 else 0) .|. (if x38 then 0x4000000000 else 0) .|. (if x39 then 0x8000000000 else 0) .|. (if x40 then 0x10000000000 else 0) .|. (if x41 then 0x20000000000 else 0) .|. (if x42 then 0x40000000000 else 0) .|. (if x43 then 0x80000000000 else 0) .|. (if x44 then 0x100000000000 else 0) .|. (if x45 then 0x200000000000 else 0) .|. (if x46 then 0x400000000000 else 0) .|. (if x47 then 0x800000000000 else 0) .|. (if x48 then 0x1000000000000 else 0) .|. (if x49 then 0x2000000000000 else 0) .|. (if x50 then 0x4000000000000 else 0) .|. (if x51 then 0x8000000000000 else 0) .|. (if x52 then 0x10000000000000 else 0) .|. (if x53 then 0x20000000000000 else 0) .|. (if x54 then 0x40000000000000 else 0) .|. (if x55 then 0x80000000000000 else 0) .|. (if x56 then 0x100000000000000 else 0) .|. (if x57 then 0x200000000000000 else 0) .|. (if x58 then 0x400000000000000 else 0) .|. (if x59 then 0x800000000000000 else 0) .|. (if x60 then 0x1000000000000000 else 0) .|. (if x61 then 0x2000000000000000 else 0) .|. (if x62 then 0x4000000000000000 else 0) .|. (if x63 then 0x8000000000000000 else 0))
  unpackX64 (MkBoolX64 !x) = (testBit x 0, testBit x 1, testBit x 2, testBit x 3, testBit x 4, testBit x 5, testBit x 6, testBit x 7, testBit x 8, testBit x 9, testBit x 10, testBit x 11, testBit x 12, testBit x 13, testBit x 14, testBit x 15, testBit x 16, testBit x 17, testBit x 18, testBit x 19, testBit x 20, testBit x 21, testBit x 22, testBit x 23, testBit x 24, testBit x 25, testBit x 26, testBit x 27, testBit x 28, testBit x 29, testBit x 30, testBit x 31, testBit x 32, testBit x 33, testBit x 34, testBit x 35, testBit x 36, testBit x 37, testBit x 38, testBit x 39, testBit x 40, testBit x 41, testBit x 42, testBit x 43, testBit x 44, testBit x 45, testBit x 46, testBit x 47, testBit x 48, testBit x 49, testBit x 50, testBit x 51, testBit x 52, testBit x 53, testBit x 54, testBit x 55, testBit x 56, testBit x 57, testBit x 58, testBit x 59, testBit x 60, testBit x 61, testBit x 62, testBit x 63)
instance Broadcast X64 Bool where
  broadcast False = MkBoolX64 0
  broadcast True = MkBoolX64 0xffffffffffffffff
  {-# INLINE broadcast #-}
instance SelectableF X64 Bool where
  selectF (MkBoolX64 !cond) (MkBoolX64 !x) (MkBoolX64 !y) = MkBoolX64 ((cond .&. x) .|. (complement cond .&. y))
  {-# INLINE selectF #-}
instance BooleanReduction X64 where
  horizontalAndBool (MkBoolX64 !cond) = cond Prelude.== 0xffffffffffffffff
  horizontalOrBool (MkBoolX64 !cond) = cond Prelude./= 0
  {-# INLINE horizontalAndBool #-}
  {-# INLINE horizontalOrBool #-}
instance PackMask X64 where
  maskToNatural (MkBoolX64 x) = fromIntegral x
  maskFromNatural x = MkBoolX64 (fromIntegral x)
  maskToInteger (MkBoolX64 x) = toInteger x
  maskFromInteger x = MkBoolX64 (fromInteger x)
  {-# INLINE maskToNatural #-}
  {-# INLINE maskFromNatural #-}
  {-# INLINE maskToInteger #-}
  {-# INLINE maskFromInteger #-}
instance EquatableF X64 Bool where
  eqF (MkBoolX64 x) (MkBoolX64 y) = MkBoolX64 (0xffffffffffffffff - xor x y)
  neF (MkBoolX64 x) (MkBoolX64 y) = MkBoolX64 (x `xor` y)
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance PackMask64 X64 where
  maskToWord64 = coerce
  maskFromWord64 = coerce
  {-# INLINE maskToWord64 #-}
  {-# INLINE maskFromWord64 #-}
instance (AllLessThan indices 64, ShuffleMany Word64# indices) => UnaryShuffleT indices X64 Bool where
  unaryShuffle (MkBoolX64 (W64# x)) = MkBoolX64 (W64# (shuffleMany# @_ @_ @indices (\_ -> x)))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 128, ShuffleMany Word64# indices) => BinaryShuffleT indices X64 Bool where
  binaryShuffle (MkBoolX64 (W64# x0)) (MkBoolX64 (W64# x1)) = MkBoolX64 (W64# (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 })))
  {-# INLINE binaryShuffle #-}
data instance X64 Float = MkFloatX64WithVec256 FloatX8# FloatX8# FloatX8# FloatX8# FloatX8# FloatX8# FloatX8# FloatX8#
instance PackX64 X64 Float where
  mkX64 (F# x0) (F# x1) (F# x2) (F# x3) (F# x4) (F# x5) (F# x6) (F# x7) (F# x8) (F# x9) (F# x10) (F# x11) (F# x12) (F# x13) (F# x14) (F# x15) (F# x16) (F# x17) (F# x18) (F# x19) (F# x20) (F# x21) (F# x22) (F# x23) (F# x24) (F# x25) (F# x26) (F# x27) (F# x28) (F# x29) (F# x30) (F# x31) (F# x32) (F# x33) (F# x34) (F# x35) (F# x36) (F# x37) (F# x38) (F# x39) (F# x40) (F# x41) (F# x42) (F# x43) (F# x44) (F# x45) (F# x46) (F# x47) (F# x48) (F# x49) (F# x50) (F# x51) (F# x52) (F# x53) (F# x54) (F# x55) (F# x56) (F# x57) (F# x58) (F# x59) (F# x60) (F# x61) (F# x62) (F# x63) = MkFloatX64WithVec256 (packFloatX8# (# x0, x1, x2, x3, x4, x5, x6, x7 #)) (packFloatX8# (# x8, x9, x10, x11, x12, x13, x14, x15 #)) (packFloatX8# (# x16, x17, x18, x19, x20, x21, x22, x23 #)) (packFloatX8# (# x24, x25, x26, x27, x28, x29, x30, x31 #)) (packFloatX8# (# x32, x33, x34, x35, x36, x37, x38, x39 #)) (packFloatX8# (# x40, x41, x42, x43, x44, x45, x46, x47 #)) (packFloatX8# (# x48, x49, x50, x51, x52, x53, x54, x55 #)) (packFloatX8# (# x56, x57, x58, x59, x60, x61, x62, x63 #))
  unpackX64 (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = case unpackFloatX8# v0 of (# x0, x1, x2, x3, x4, x5, x6, x7 #) -> case unpackFloatX8# v1 of (# x8, x9, x10, x11, x12, x13, x14, x15 #) -> case unpackFloatX8# v2 of (# x16, x17, x18, x19, x20, x21, x22, x23 #) -> case unpackFloatX8# v3 of (# x24, x25, x26, x27, x28, x29, x30, x31 #) -> case unpackFloatX8# v4 of (# x32, x33, x34, x35, x36, x37, x38, x39 #) -> case unpackFloatX8# v5 of (# x40, x41, x42, x43, x44, x45, x46, x47 #) -> case unpackFloatX8# v6 of (# x48, x49, x50, x51, x52, x53, x54, x55 #) -> case unpackFloatX8# v7 of (# x56, x57, x58, x59, x60, x61, x62, x63 #) -> (F# x0, F# x1, F# x2, F# x3, F# x4, F# x5, F# x6, F# x7, F# x8, F# x9, F# x10, F# x11, F# x12, F# x13, F# x14, F# x15, F# x16, F# x17, F# x18, F# x19, F# x20, F# x21, F# x22, F# x23, F# x24, F# x25, F# x26, F# x27, F# x28, F# x29, F# x30, F# x31, F# x32, F# x33, F# x34, F# x35, F# x36, F# x37, F# x38, F# x39, F# x40, F# x41, F# x42, F# x43, F# x44, F# x45, F# x46, F# x47, F# x48, F# x49, F# x50, F# x51, F# x52, F# x53, F# x54, F# x55, F# x56, F# x57, F# x58, F# x59, F# x60, F# x61, F# x62, F# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Float where
  broadcast (F# x) = let !v = broadcastFloatX8# x in MkFloatX64WithVec256 v v v v v v v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Float where
  selectF (MkBoolX64 !cond) (MkFloatX64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) (MkFloatX64WithVec256 y0 y1 y2 y3 y4 y5 y6 y7) = MkFloatX64WithVec256 (selectFloatX8# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectFloatX8# (fromIntegral $ cond `unsafeShiftR` 8) x1 y1) (selectFloatX8# (fromIntegral $ cond `unsafeShiftR` 16) x2 y2) (selectFloatX8# (fromIntegral $ cond `unsafeShiftR` 24) x3 y3) (selectFloatX8# (fromIntegral $ cond `unsafeShiftR` 32) x4 y4) (selectFloatX8# (fromIntegral $ cond `unsafeShiftR` 40) x5 y5) (selectFloatX8# (fromIntegral $ cond `unsafeShiftR` 48) x6 y6) (selectFloatX8# (fromIntegral $ cond `unsafeShiftR` 56) x7 y7)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany FloatX8# [i0, i1, i2, i3, i4, i5, i6, i7], ShuffleMany FloatX8# [i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany FloatX8# [i16, i17, i18, i19, i20, i21, i22, i23], ShuffleMany FloatX8# [i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany FloatX8# [i32, i33, i34, i35, i36, i37, i38, i39], ShuffleMany FloatX8# [i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany FloatX8# [i48, i49, i50, i51, i52, i53, i54, i55], ShuffleMany FloatX8# [i56, i57, i58, i59, i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Float where
  unaryShuffle (MkFloatX64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkFloatX64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany FloatX8# [i0, i1, i2, i3, i4, i5, i6, i7], ShuffleMany FloatX8# [i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany FloatX8# [i16, i17, i18, i19, i20, i21, i22, i23], ShuffleMany FloatX8# [i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany FloatX8# [i32, i33, i34, i35, i36, i37, i38, i39], ShuffleMany FloatX8# [i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany FloatX8# [i48, i49, i50, i51, i52, i53, i54, i55], ShuffleMany FloatX8# [i56, i57, i58, i59, i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Float where
  binaryShuffle (MkFloatX64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) (MkFloatX64WithVec256 x8 x9 x10 x11 x12 x13 x14 x15) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; _ -> x15 } } in MkFloatX64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Float where
  eqF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (eqFloatX8# u0 v0)) .|. (fromIntegral (eqFloatX8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (eqFloatX8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (eqFloatX8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (eqFloatX8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (eqFloatX8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (eqFloatX8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (eqFloatX8# u7 v7) `unsafeShiftL` 56)
  {-# INLINE eqF #-}
instance OrderedF X64 Float where
  ltF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (ltFloatX8# u0 v0)) .|. (fromIntegral (ltFloatX8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (ltFloatX8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (ltFloatX8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (ltFloatX8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (ltFloatX8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (ltFloatX8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (ltFloatX8# u7 v7) `unsafeShiftL` 56)
  leF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (leFloatX8# u0 v0)) .|. (fromIntegral (leFloatX8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (leFloatX8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (leFloatX8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (leFloatX8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (leFloatX8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (leFloatX8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (leFloatX8# u7 v7) `unsafeShiftL` 56)
  gtF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (gtFloatX8# u0 v0)) .|. (fromIntegral (gtFloatX8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (gtFloatX8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (gtFloatX8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (gtFloatX8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (gtFloatX8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (gtFloatX8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (gtFloatX8# u7 v7) `unsafeShiftL` 56)
  geF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (geFloatX8# u0 v0)) .|. (fromIntegral (geFloatX8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (geFloatX8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (geFloatX8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (geFloatX8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (geFloatX8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (geFloatX8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (geFloatX8# u7 v7) `unsafeShiftL` 56)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Float) where
  type MinMaxIsCompatibleWithOrd (X64 Float) = Unsatisfiable (Text "This instance is not compatible with the min/max functions in Ord")
  min (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkFloatX64WithVec256 (minimumFloatX8# u0 v0) (minimumFloatX8# u1 v1) (minimumFloatX8# u2 v2) (minimumFloatX8# u3 v3) (minimumFloatX8# u4 v4) (minimumFloatX8# u5 v5) (minimumFloatX8# u6 v6) (minimumFloatX8# u7 v7)
  max (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkFloatX64WithVec256 (maximumFloatX8# u0 v0) (maximumFloatX8# u1 v1) (maximumFloatX8# u2 v2) (maximumFloatX8# u3 v3) (maximumFloatX8# u4 v4) (maximumFloatX8# u5 v5) (maximumFloatX8# u6 v6) (maximumFloatX8# u7 v7)
  minimumNumber (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkFloatX64WithVec256 (minimumNumberFloatX8# u0 v0) (minimumNumberFloatX8# u1 v1) (minimumNumberFloatX8# u2 v2) (minimumNumberFloatX8# u3 v3) (minimumNumberFloatX8# u4 v4) (minimumNumberFloatX8# u5 v5) (minimumNumberFloatX8# u6 v6) (minimumNumberFloatX8# u7 v7)
  maximumNumber (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkFloatX64WithVec256 (maximumNumberFloatX8# u0 v0) (maximumNumberFloatX8# u1 v1) (maximumNumberFloatX8# u2 v2) (maximumNumberFloatX8# u3 v3) (maximumNumberFloatX8# u4 v4) (maximumNumberFloatX8# u5 v5) (maximumNumberFloatX8# u6 v6) (maximumNumberFloatX8# u7 v7)
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
-- | Lane-wise negation of @X64 Float@.
-- This is a monomorphic function (rather than a class method) so that
-- rewrite rules can turn negated products into fused multiply-add operations.
negateX64Float :: X64 Float -> X64 Float
negateX64Float (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) = MkFloatX64WithVec256 (negateFloatX8# u0) (negateFloatX8# u1) (negateFloatX8# u2) (negateFloatX8# u3) (negateFloatX8# u4) (negateFloatX8# u5) (negateFloatX8# u6) (negateFloatX8# u7)
#if defined(USE_FMA)
{-# INLINE [0] negateX64Float #-}
#else
{-# INLINE negateX64Float #-}
#endif
instance NumF X64 Float where
  plusF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkFloatX64WithVec256 (plusFloatX8# u0 v0) (plusFloatX8# u1 v1) (plusFloatX8# u2 v2) (plusFloatX8# u3 v3) (plusFloatX8# u4 v4) (plusFloatX8# u5 v5) (plusFloatX8# u6 v6) (plusFloatX8# u7 v7)
  minusF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkFloatX64WithVec256 (minusFloatX8# u0 v0) (minusFloatX8# u1 v1) (minusFloatX8# u2 v2) (minusFloatX8# u3 v3) (minusFloatX8# u4 v4) (minusFloatX8# u5 v5) (minusFloatX8# u6 v6) (minusFloatX8# u7 v7)
  timesF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkFloatX64WithVec256 (timesFloatX8# u0 v0) (timesFloatX8# u1 v1) (timesFloatX8# u2 v2) (timesFloatX8# u3 v3) (timesFloatX8# u4 v4) (timesFloatX8# u5 v5) (timesFloatX8# u6 v6) (timesFloatX8# u7 v7)
  negateF = negateX64Float
  absF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) = MkFloatX64WithVec256 (absFloatX8# u0) (absFloatX8# u1) (absFloatX8# u2) (absFloatX8# u3) (absFloatX8# u4) (absFloatX8# u5) (absFloatX8# u6) (absFloatX8# u7)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance FractionalF X64 Float where
  divideF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkFloatX64WithVec256 (divideFloatX8# u0 v0) (divideFloatX8# u1 v1) (divideFloatX8# u2 v2) (divideFloatX8# u3 v3) (divideFloatX8# u4 v4) (divideFloatX8# u5 v5) (divideFloatX8# u6 v6) (divideFloatX8# u7 v7)
  {-# INLINE divideF #-}
instance FloatingF X64 Float where
  sqrtF (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) = MkFloatX64WithVec256 (sqrtFloatX8# u0) (sqrtFloatX8# u1) (sqrtFloatX8# u2) (sqrtFloatX8# u3) (sqrtFloatX8# u4) (sqrtFloatX8# u5) (sqrtFloatX8# u6) (sqrtFloatX8# u7)
  {-# INLINE sqrtF #-}
instance HasFMA => FusedMultiplyAdd (X64 Float) where
#if defined(USE_FMA)
  fusedMultiplyAdd (MkFloatX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) (MkFloatX64WithVec256 w0 w1 w2 w3 w4 w5 w6 w7) = MkFloatX64WithVec256 (fmaddFloatX8# u0 v0 w0) (fmaddFloatX8# u1 v1 w1) (fmaddFloatX8# u2 v2 w2) (fmaddFloatX8# u3 v3 w3) (fmaddFloatX8# u4 v4 w4) (fmaddFloatX8# u5 v5 w5) (fmaddFloatX8# u6 v6 w6) (fmaddFloatX8# u7 v7 w7)
  {-# INLINE fusedMultiplyAdd #-}
#else
  fusedMultiplyAdd _ _ _ = fmaIsDisabled
#endif
#if defined(USE_FMA)
{-# RULES
"Fusible/*+/X64 Float" forall a b c.
  a F.* b F.+ c = fusedMultiplyAdd a b c :: X64 Float
"Fusible/*-/X64 Float" forall a b c.
  a F.* b F.- c = fusedMultiplyAdd a b (negateX64Float c) :: X64 Float
"Fusible/-*+/X64 Float" forall a b c.
  negateX64Float (a F.* b) F.+ c = fusedMultiplyAdd (negateX64Float a) b c :: X64 Float
"Fusible/-*-/X64 Float" forall a b c.
  negateX64Float (a F.* b) F.- c = fusedMultiplyAdd (negateX64Float a) b (negateX64Float c) :: X64 Float
"Fusible/+*/X64 Float" forall a b c.
  a F.+ b F.* c = fusedMultiplyAdd b c a :: X64 Float
"Fusible/-*/X64 Float" forall a b c.
  a F.- b F.* c = fusedMultiplyAdd (negateX64Float b) c a :: X64 Float
  #-}
#endif
instance EnumFromZero_ X64 Float where
  enumFromZero = MkFloatX64WithVec256 (packFloatX8# (# 0.0#, 1.0#, 2.0#, 3.0#, 4.0#, 5.0#, 6.0#, 7.0# #)) (packFloatX8# (# 8.0#, 9.0#, 10.0#, 11.0#, 12.0#, 13.0#, 14.0#, 15.0# #)) (packFloatX8# (# 16.0#, 17.0#, 18.0#, 19.0#, 20.0#, 21.0#, 22.0#, 23.0# #)) (packFloatX8# (# 24.0#, 25.0#, 26.0#, 27.0#, 28.0#, 29.0#, 30.0#, 31.0# #)) (packFloatX8# (# 32.0#, 33.0#, 34.0#, 35.0#, 36.0#, 37.0#, 38.0#, 39.0# #)) (packFloatX8# (# 40.0#, 41.0#, 42.0#, 43.0#, 44.0#, 45.0#, 46.0#, 47.0# #)) (packFloatX8# (# 48.0#, 49.0#, 50.0#, 51.0#, 52.0#, 53.0#, 54.0#, 55.0# #)) (packFloatX8# (# 56.0#, 57.0#, 58.0#, 59.0#, 60.0#, 61.0#, 62.0#, 63.0# #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Float where
  indexByteArraySIMD# ba i = MkFloatX64WithVec256 (indexFloatArrayAsFloatX8# ba i) (indexFloatArrayAsFloatX8# ba (i +# 8#)) (indexFloatArrayAsFloatX8# ba (i +# 16#)) (indexFloatArrayAsFloatX8# ba (i +# 24#)) (indexFloatArrayAsFloatX8# ba (i +# 32#)) (indexFloatArrayAsFloatX8# ba (i +# 40#)) (indexFloatArrayAsFloatX8# ba (i +# 48#)) (indexFloatArrayAsFloatX8# ba (i +# 56#))
  readByteArraySIMD# mba i s0 = case readFloatArrayAsFloatX8# mba i s0 of (# s1, v0 #) -> case readFloatArrayAsFloatX8# mba (i +# 8#) s1 of (# s2, v1 #) -> case readFloatArrayAsFloatX8# mba (i +# 16#) s2 of (# s3, v2 #) -> case readFloatArrayAsFloatX8# mba (i +# 24#) s3 of (# s4, v3 #) -> case readFloatArrayAsFloatX8# mba (i +# 32#) s4 of (# s5, v4 #) -> case readFloatArrayAsFloatX8# mba (i +# 40#) s5 of (# s6, v5 #) -> case readFloatArrayAsFloatX8# mba (i +# 48#) s6 of (# s7, v6 #) -> case readFloatArrayAsFloatX8# mba (i +# 56#) s7 of (# s8, v7 #) -> (# s8, MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 #)
  writeByteArraySIMD# mba i (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) s0 = case writeFloatArrayAsFloatX8# mba i v0 s0 of s1 -> case writeFloatArrayAsFloatX8# mba (i +# 8#) v1 s1 of s2 -> case writeFloatArrayAsFloatX8# mba (i +# 16#) v2 s2 of s3 -> case writeFloatArrayAsFloatX8# mba (i +# 24#) v3 s3 of s4 -> case writeFloatArrayAsFloatX8# mba (i +# 32#) v4 s4 of s5 -> case writeFloatArrayAsFloatX8# mba (i +# 40#) v5 s5 of s6 -> case writeFloatArrayAsFloatX8# mba (i +# 48#) v6 s6 of s7 -> writeFloatArrayAsFloatX8# mba (i +# 56#) v7 s7
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Float where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readFloatOffAddrAsFloatX8# addr i s0 of (# s1, v0 #) -> case readFloatOffAddrAsFloatX8# addr (i +# 8#) s1 of (# s2, v1 #) -> case readFloatOffAddrAsFloatX8# addr (i +# 16#) s2 of (# s3, v2 #) -> case readFloatOffAddrAsFloatX8# addr (i +# 24#) s3 of (# s4, v3 #) -> case readFloatOffAddrAsFloatX8# addr (i +# 32#) s4 of (# s5, v4 #) -> case readFloatOffAddrAsFloatX8# addr (i +# 40#) s5 of (# s6, v5 #) -> case readFloatOffAddrAsFloatX8# addr (i +# 48#) s6 of (# s7, v6 #) -> case readFloatOffAddrAsFloatX8# addr (i +# 56#) s7 of (# s8, v7 #) -> (# s8, MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkFloatX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = IO (\s0 -> case writeFloatOffAddrAsFloatX8# addr i v0 s0 of s1 -> case writeFloatOffAddrAsFloatX8# addr (i +# 8#) v1 s1 of s2 -> case writeFloatOffAddrAsFloatX8# addr (i +# 16#) v2 s2 of s3 -> case writeFloatOffAddrAsFloatX8# addr (i +# 24#) v3 s3 of s4 -> case writeFloatOffAddrAsFloatX8# addr (i +# 32#) v4 s4 of s5 -> case writeFloatOffAddrAsFloatX8# addr (i +# 40#) v5 s5 of s6 -> case writeFloatOffAddrAsFloatX8# addr (i +# 48#) v6 s6 of s7 -> case writeFloatOffAddrAsFloatX8# addr (i +# 56#) v7 s7 of s8 -> (# s8, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X64 Double = MkDoubleX64WithVec256 DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4# DoubleX4#
instance PackX64 X64 Double where
  mkX64 (D# x0) (D# x1) (D# x2) (D# x3) (D# x4) (D# x5) (D# x6) (D# x7) (D# x8) (D# x9) (D# x10) (D# x11) (D# x12) (D# x13) (D# x14) (D# x15) (D# x16) (D# x17) (D# x18) (D# x19) (D# x20) (D# x21) (D# x22) (D# x23) (D# x24) (D# x25) (D# x26) (D# x27) (D# x28) (D# x29) (D# x30) (D# x31) (D# x32) (D# x33) (D# x34) (D# x35) (D# x36) (D# x37) (D# x38) (D# x39) (D# x40) (D# x41) (D# x42) (D# x43) (D# x44) (D# x45) (D# x46) (D# x47) (D# x48) (D# x49) (D# x50) (D# x51) (D# x52) (D# x53) (D# x54) (D# x55) (D# x56) (D# x57) (D# x58) (D# x59) (D# x60) (D# x61) (D# x62) (D# x63) = MkDoubleX64WithVec256 (packDoubleX4# (# x0, x1, x2, x3 #)) (packDoubleX4# (# x4, x5, x6, x7 #)) (packDoubleX4# (# x8, x9, x10, x11 #)) (packDoubleX4# (# x12, x13, x14, x15 #)) (packDoubleX4# (# x16, x17, x18, x19 #)) (packDoubleX4# (# x20, x21, x22, x23 #)) (packDoubleX4# (# x24, x25, x26, x27 #)) (packDoubleX4# (# x28, x29, x30, x31 #)) (packDoubleX4# (# x32, x33, x34, x35 #)) (packDoubleX4# (# x36, x37, x38, x39 #)) (packDoubleX4# (# x40, x41, x42, x43 #)) (packDoubleX4# (# x44, x45, x46, x47 #)) (packDoubleX4# (# x48, x49, x50, x51 #)) (packDoubleX4# (# x52, x53, x54, x55 #)) (packDoubleX4# (# x56, x57, x58, x59 #)) (packDoubleX4# (# x60, x61, x62, x63 #))
  unpackX64 (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = case unpackDoubleX4# v0 of (# x0, x1, x2, x3 #) -> case unpackDoubleX4# v1 of (# x4, x5, x6, x7 #) -> case unpackDoubleX4# v2 of (# x8, x9, x10, x11 #) -> case unpackDoubleX4# v3 of (# x12, x13, x14, x15 #) -> case unpackDoubleX4# v4 of (# x16, x17, x18, x19 #) -> case unpackDoubleX4# v5 of (# x20, x21, x22, x23 #) -> case unpackDoubleX4# v6 of (# x24, x25, x26, x27 #) -> case unpackDoubleX4# v7 of (# x28, x29, x30, x31 #) -> case unpackDoubleX4# v8 of (# x32, x33, x34, x35 #) -> case unpackDoubleX4# v9 of (# x36, x37, x38, x39 #) -> case unpackDoubleX4# v10 of (# x40, x41, x42, x43 #) -> case unpackDoubleX4# v11 of (# x44, x45, x46, x47 #) -> case unpackDoubleX4# v12 of (# x48, x49, x50, x51 #) -> case unpackDoubleX4# v13 of (# x52, x53, x54, x55 #) -> case unpackDoubleX4# v14 of (# x56, x57, x58, x59 #) -> case unpackDoubleX4# v15 of (# x60, x61, x62, x63 #) -> (D# x0, D# x1, D# x2, D# x3, D# x4, D# x5, D# x6, D# x7, D# x8, D# x9, D# x10, D# x11, D# x12, D# x13, D# x14, D# x15, D# x16, D# x17, D# x18, D# x19, D# x20, D# x21, D# x22, D# x23, D# x24, D# x25, D# x26, D# x27, D# x28, D# x29, D# x30, D# x31, D# x32, D# x33, D# x34, D# x35, D# x36, D# x37, D# x38, D# x39, D# x40, D# x41, D# x42, D# x43, D# x44, D# x45, D# x46, D# x47, D# x48, D# x49, D# x50, D# x51, D# x52, D# x53, D# x54, D# x55, D# x56, D# x57, D# x58, D# x59, D# x60, D# x61, D# x62, D# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Double where
  broadcast (D# x) = let !v = broadcastDoubleX4# x in MkDoubleX64WithVec256 v v v v v v v v v v v v v v v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Double where
  selectF (MkBoolX64 !cond) (MkDoubleX64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) (MkDoubleX64WithVec256 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15) = MkDoubleX64WithVec256 (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 4) x1 y1) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 8) x2 y2) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 12) x3 y3) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 16) x4 y4) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 20) x5 y5) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 24) x6 y6) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 28) x7 y7) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 32) x8 y8) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 36) x9 y9) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 40) x10 y10) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 44) x11 y11) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 48) x12 y12) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 52) x13 y13) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 56) x14 y14) (selectDoubleX4# (fromIntegral $ cond `unsafeShiftR` 60) x15 y15)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany DoubleX4# [i0, i1, i2, i3], ShuffleMany DoubleX4# [i4, i5, i6, i7], ShuffleMany DoubleX4# [i8, i9, i10, i11], ShuffleMany DoubleX4# [i12, i13, i14, i15], ShuffleMany DoubleX4# [i16, i17, i18, i19], ShuffleMany DoubleX4# [i20, i21, i22, i23], ShuffleMany DoubleX4# [i24, i25, i26, i27], ShuffleMany DoubleX4# [i28, i29, i30, i31], ShuffleMany DoubleX4# [i32, i33, i34, i35], ShuffleMany DoubleX4# [i36, i37, i38, i39], ShuffleMany DoubleX4# [i40, i41, i42, i43], ShuffleMany DoubleX4# [i44, i45, i46, i47], ShuffleMany DoubleX4# [i48, i49, i50, i51], ShuffleMany DoubleX4# [i52, i53, i54, i55], ShuffleMany DoubleX4# [i56, i57, i58, i59], ShuffleMany DoubleX4# [i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Double where
  unaryShuffle (MkDoubleX64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; _ -> x15 } } in MkDoubleX64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3] sources) (shuffleMany# @_ @_ @[i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11] sources) (shuffleMany# @_ @_ @[i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19] sources) (shuffleMany# @_ @_ @[i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27] sources) (shuffleMany# @_ @_ @[i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35] sources) (shuffleMany# @_ @_ @[i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43] sources) (shuffleMany# @_ @_ @[i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51] sources) (shuffleMany# @_ @_ @[i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59] sources) (shuffleMany# @_ @_ @[i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany DoubleX4# [i0, i1, i2, i3], ShuffleMany DoubleX4# [i4, i5, i6, i7], ShuffleMany DoubleX4# [i8, i9, i10, i11], ShuffleMany DoubleX4# [i12, i13, i14, i15], ShuffleMany DoubleX4# [i16, i17, i18, i19], ShuffleMany DoubleX4# [i20, i21, i22, i23], ShuffleMany DoubleX4# [i24, i25, i26, i27], ShuffleMany DoubleX4# [i28, i29, i30, i31], ShuffleMany DoubleX4# [i32, i33, i34, i35], ShuffleMany DoubleX4# [i36, i37, i38, i39], ShuffleMany DoubleX4# [i40, i41, i42, i43], ShuffleMany DoubleX4# [i44, i45, i46, i47], ShuffleMany DoubleX4# [i48, i49, i50, i51], ShuffleMany DoubleX4# [i52, i53, i54, i55], ShuffleMany DoubleX4# [i56, i57, i58, i59], ShuffleMany DoubleX4# [i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Double where
  binaryShuffle (MkDoubleX64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) (MkDoubleX64WithVec256 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; 15 -> x15; 16 -> x16; 17 -> x17; 18 -> x18; 19 -> x19; 20 -> x20; 21 -> x21; 22 -> x22; 23 -> x23; 24 -> x24; 25 -> x25; 26 -> x26; 27 -> x27; 28 -> x28; 29 -> x29; 30 -> x30; _ -> x31 } } in MkDoubleX64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3] sources) (shuffleMany# @_ @_ @[i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11] sources) (shuffleMany# @_ @_ @[i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19] sources) (shuffleMany# @_ @_ @[i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27] sources) (shuffleMany# @_ @_ @[i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35] sources) (shuffleMany# @_ @_ @[i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43] sources) (shuffleMany# @_ @_ @[i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51] sources) (shuffleMany# @_ @_ @[i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59] sources) (shuffleMany# @_ @_ @[i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Double where
  eqF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (eqDoubleX4# u0 v0)) .|. (fromIntegral (eqDoubleX4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (eqDoubleX4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (eqDoubleX4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (eqDoubleX4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (eqDoubleX4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (eqDoubleX4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (eqDoubleX4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (eqDoubleX4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (eqDoubleX4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (eqDoubleX4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (eqDoubleX4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (eqDoubleX4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (eqDoubleX4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (eqDoubleX4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (eqDoubleX4# u15 v15) `unsafeShiftL` 60)
  {-# INLINE eqF #-}
instance OrderedF X64 Double where
  ltF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (ltDoubleX4# u0 v0)) .|. (fromIntegral (ltDoubleX4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (ltDoubleX4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (ltDoubleX4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (ltDoubleX4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (ltDoubleX4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (ltDoubleX4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (ltDoubleX4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (ltDoubleX4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (ltDoubleX4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (ltDoubleX4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (ltDoubleX4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (ltDoubleX4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (ltDoubleX4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (ltDoubleX4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (ltDoubleX4# u15 v15) `unsafeShiftL` 60)
  leF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (leDoubleX4# u0 v0)) .|. (fromIntegral (leDoubleX4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (leDoubleX4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (leDoubleX4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (leDoubleX4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (leDoubleX4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (leDoubleX4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (leDoubleX4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (leDoubleX4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (leDoubleX4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (leDoubleX4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (leDoubleX4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (leDoubleX4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (leDoubleX4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (leDoubleX4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (leDoubleX4# u15 v15) `unsafeShiftL` 60)
  gtF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (gtDoubleX4# u0 v0)) .|. (fromIntegral (gtDoubleX4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (gtDoubleX4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (gtDoubleX4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (gtDoubleX4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (gtDoubleX4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (gtDoubleX4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (gtDoubleX4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (gtDoubleX4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (gtDoubleX4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (gtDoubleX4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (gtDoubleX4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (gtDoubleX4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (gtDoubleX4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (gtDoubleX4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (gtDoubleX4# u15 v15) `unsafeShiftL` 60)
  geF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (geDoubleX4# u0 v0)) .|. (fromIntegral (geDoubleX4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (geDoubleX4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (geDoubleX4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (geDoubleX4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (geDoubleX4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (geDoubleX4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (geDoubleX4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (geDoubleX4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (geDoubleX4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (geDoubleX4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (geDoubleX4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (geDoubleX4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (geDoubleX4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (geDoubleX4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (geDoubleX4# u15 v15) `unsafeShiftL` 60)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Double) where
  type MinMaxIsCompatibleWithOrd (X64 Double) = Unsatisfiable (Text "This instance is not compatible with the min/max functions in Ord")
  min (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkDoubleX64WithVec256 (minimumDoubleX4# u0 v0) (minimumDoubleX4# u1 v1) (minimumDoubleX4# u2 v2) (minimumDoubleX4# u3 v3) (minimumDoubleX4# u4 v4) (minimumDoubleX4# u5 v5) (minimumDoubleX4# u6 v6) (minimumDoubleX4# u7 v7) (minimumDoubleX4# u8 v8) (minimumDoubleX4# u9 v9) (minimumDoubleX4# u10 v10) (minimumDoubleX4# u11 v11) (minimumDoubleX4# u12 v12) (minimumDoubleX4# u13 v13) (minimumDoubleX4# u14 v14) (minimumDoubleX4# u15 v15)
  max (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkDoubleX64WithVec256 (maximumDoubleX4# u0 v0) (maximumDoubleX4# u1 v1) (maximumDoubleX4# u2 v2) (maximumDoubleX4# u3 v3) (maximumDoubleX4# u4 v4) (maximumDoubleX4# u5 v5) (maximumDoubleX4# u6 v6) (maximumDoubleX4# u7 v7) (maximumDoubleX4# u8 v8) (maximumDoubleX4# u9 v9) (maximumDoubleX4# u10 v10) (maximumDoubleX4# u11 v11) (maximumDoubleX4# u12 v12) (maximumDoubleX4# u13 v13) (maximumDoubleX4# u14 v14) (maximumDoubleX4# u15 v15)
  minimumNumber (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkDoubleX64WithVec256 (minimumNumberDoubleX4# u0 v0) (minimumNumberDoubleX4# u1 v1) (minimumNumberDoubleX4# u2 v2) (minimumNumberDoubleX4# u3 v3) (minimumNumberDoubleX4# u4 v4) (minimumNumberDoubleX4# u5 v5) (minimumNumberDoubleX4# u6 v6) (minimumNumberDoubleX4# u7 v7) (minimumNumberDoubleX4# u8 v8) (minimumNumberDoubleX4# u9 v9) (minimumNumberDoubleX4# u10 v10) (minimumNumberDoubleX4# u11 v11) (minimumNumberDoubleX4# u12 v12) (minimumNumberDoubleX4# u13 v13) (minimumNumberDoubleX4# u14 v14) (minimumNumberDoubleX4# u15 v15)
  maximumNumber (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkDoubleX64WithVec256 (maximumNumberDoubleX4# u0 v0) (maximumNumberDoubleX4# u1 v1) (maximumNumberDoubleX4# u2 v2) (maximumNumberDoubleX4# u3 v3) (maximumNumberDoubleX4# u4 v4) (maximumNumberDoubleX4# u5 v5) (maximumNumberDoubleX4# u6 v6) (maximumNumberDoubleX4# u7 v7) (maximumNumberDoubleX4# u8 v8) (maximumNumberDoubleX4# u9 v9) (maximumNumberDoubleX4# u10 v10) (maximumNumberDoubleX4# u11 v11) (maximumNumberDoubleX4# u12 v12) (maximumNumberDoubleX4# u13 v13) (maximumNumberDoubleX4# u14 v14) (maximumNumberDoubleX4# u15 v15)
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
-- | Lane-wise negation of @X64 Double@.
-- This is a monomorphic function (rather than a class method) so that
-- rewrite rules can turn negated products into fused multiply-add operations.
negateX64Double :: X64 Double -> X64 Double
negateX64Double (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) = MkDoubleX64WithVec256 (negateDoubleX4# u0) (negateDoubleX4# u1) (negateDoubleX4# u2) (negateDoubleX4# u3) (negateDoubleX4# u4) (negateDoubleX4# u5) (negateDoubleX4# u6) (negateDoubleX4# u7) (negateDoubleX4# u8) (negateDoubleX4# u9) (negateDoubleX4# u10) (negateDoubleX4# u11) (negateDoubleX4# u12) (negateDoubleX4# u13) (negateDoubleX4# u14) (negateDoubleX4# u15)
#if defined(USE_FMA)
{-# INLINE [0] negateX64Double #-}
#else
{-# INLINE negateX64Double #-}
#endif
instance NumF X64 Double where
  plusF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkDoubleX64WithVec256 (plusDoubleX4# u0 v0) (plusDoubleX4# u1 v1) (plusDoubleX4# u2 v2) (plusDoubleX4# u3 v3) (plusDoubleX4# u4 v4) (plusDoubleX4# u5 v5) (plusDoubleX4# u6 v6) (plusDoubleX4# u7 v7) (plusDoubleX4# u8 v8) (plusDoubleX4# u9 v9) (plusDoubleX4# u10 v10) (plusDoubleX4# u11 v11) (plusDoubleX4# u12 v12) (plusDoubleX4# u13 v13) (plusDoubleX4# u14 v14) (plusDoubleX4# u15 v15)
  minusF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkDoubleX64WithVec256 (minusDoubleX4# u0 v0) (minusDoubleX4# u1 v1) (minusDoubleX4# u2 v2) (minusDoubleX4# u3 v3) (minusDoubleX4# u4 v4) (minusDoubleX4# u5 v5) (minusDoubleX4# u6 v6) (minusDoubleX4# u7 v7) (minusDoubleX4# u8 v8) (minusDoubleX4# u9 v9) (minusDoubleX4# u10 v10) (minusDoubleX4# u11 v11) (minusDoubleX4# u12 v12) (minusDoubleX4# u13 v13) (minusDoubleX4# u14 v14) (minusDoubleX4# u15 v15)
  timesF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkDoubleX64WithVec256 (timesDoubleX4# u0 v0) (timesDoubleX4# u1 v1) (timesDoubleX4# u2 v2) (timesDoubleX4# u3 v3) (timesDoubleX4# u4 v4) (timesDoubleX4# u5 v5) (timesDoubleX4# u6 v6) (timesDoubleX4# u7 v7) (timesDoubleX4# u8 v8) (timesDoubleX4# u9 v9) (timesDoubleX4# u10 v10) (timesDoubleX4# u11 v11) (timesDoubleX4# u12 v12) (timesDoubleX4# u13 v13) (timesDoubleX4# u14 v14) (timesDoubleX4# u15 v15)
  negateF = negateX64Double
  absF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) = MkDoubleX64WithVec256 (absDoubleX4# u0) (absDoubleX4# u1) (absDoubleX4# u2) (absDoubleX4# u3) (absDoubleX4# u4) (absDoubleX4# u5) (absDoubleX4# u6) (absDoubleX4# u7) (absDoubleX4# u8) (absDoubleX4# u9) (absDoubleX4# u10) (absDoubleX4# u11) (absDoubleX4# u12) (absDoubleX4# u13) (absDoubleX4# u14) (absDoubleX4# u15)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance FractionalF X64 Double where
  divideF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkDoubleX64WithVec256 (divideDoubleX4# u0 v0) (divideDoubleX4# u1 v1) (divideDoubleX4# u2 v2) (divideDoubleX4# u3 v3) (divideDoubleX4# u4 v4) (divideDoubleX4# u5 v5) (divideDoubleX4# u6 v6) (divideDoubleX4# u7 v7) (divideDoubleX4# u8 v8) (divideDoubleX4# u9 v9) (divideDoubleX4# u10 v10) (divideDoubleX4# u11 v11) (divideDoubleX4# u12 v12) (divideDoubleX4# u13 v13) (divideDoubleX4# u14 v14) (divideDoubleX4# u15 v15)
  {-# INLINE divideF #-}
instance FloatingF X64 Double where
  sqrtF (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) = MkDoubleX64WithVec256 (sqrtDoubleX4# u0) (sqrtDoubleX4# u1) (sqrtDoubleX4# u2) (sqrtDoubleX4# u3) (sqrtDoubleX4# u4) (sqrtDoubleX4# u5) (sqrtDoubleX4# u6) (sqrtDoubleX4# u7) (sqrtDoubleX4# u8) (sqrtDoubleX4# u9) (sqrtDoubleX4# u10) (sqrtDoubleX4# u11) (sqrtDoubleX4# u12) (sqrtDoubleX4# u13) (sqrtDoubleX4# u14) (sqrtDoubleX4# u15)
  {-# INLINE sqrtF #-}
instance HasFMA => FusedMultiplyAdd (X64 Double) where
#if defined(USE_FMA)
  fusedMultiplyAdd (MkDoubleX64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) (MkDoubleX64WithVec256 w0 w1 w2 w3 w4 w5 w6 w7 w8 w9 w10 w11 w12 w13 w14 w15) = MkDoubleX64WithVec256 (fmaddDoubleX4# u0 v0 w0) (fmaddDoubleX4# u1 v1 w1) (fmaddDoubleX4# u2 v2 w2) (fmaddDoubleX4# u3 v3 w3) (fmaddDoubleX4# u4 v4 w4) (fmaddDoubleX4# u5 v5 w5) (fmaddDoubleX4# u6 v6 w6) (fmaddDoubleX4# u7 v7 w7) (fmaddDoubleX4# u8 v8 w8) (fmaddDoubleX4# u9 v9 w9) (fmaddDoubleX4# u10 v10 w10) (fmaddDoubleX4# u11 v11 w11) (fmaddDoubleX4# u12 v12 w12) (fmaddDoubleX4# u13 v13 w13) (fmaddDoubleX4# u14 v14 w14) (fmaddDoubleX4# u15 v15 w15)
  {-# INLINE fusedMultiplyAdd #-}
#else
  fusedMultiplyAdd _ _ _ = fmaIsDisabled
#endif
#if defined(USE_FMA)
{-# RULES
"Fusible/*+/X64 Double" forall a b c.
  a F.* b F.+ c = fusedMultiplyAdd a b c :: X64 Double
"Fusible/*-/X64 Double" forall a b c.
  a F.* b F.- c = fusedMultiplyAdd a b (negateX64Double c) :: X64 Double
"Fusible/-*+/X64 Double" forall a b c.
  negateX64Double (a F.* b) F.+ c = fusedMultiplyAdd (negateX64Double a) b c :: X64 Double
"Fusible/-*-/X64 Double" forall a b c.
  negateX64Double (a F.* b) F.- c = fusedMultiplyAdd (negateX64Double a) b (negateX64Double c) :: X64 Double
"Fusible/+*/X64 Double" forall a b c.
  a F.+ b F.* c = fusedMultiplyAdd b c a :: X64 Double
"Fusible/-*/X64 Double" forall a b c.
  a F.- b F.* c = fusedMultiplyAdd (negateX64Double b) c a :: X64 Double
  #-}
#endif
instance EnumFromZero_ X64 Double where
  enumFromZero = MkDoubleX64WithVec256 (packDoubleX4# (# 0.0##, 1.0##, 2.0##, 3.0## #)) (packDoubleX4# (# 4.0##, 5.0##, 6.0##, 7.0## #)) (packDoubleX4# (# 8.0##, 9.0##, 10.0##, 11.0## #)) (packDoubleX4# (# 12.0##, 13.0##, 14.0##, 15.0## #)) (packDoubleX4# (# 16.0##, 17.0##, 18.0##, 19.0## #)) (packDoubleX4# (# 20.0##, 21.0##, 22.0##, 23.0## #)) (packDoubleX4# (# 24.0##, 25.0##, 26.0##, 27.0## #)) (packDoubleX4# (# 28.0##, 29.0##, 30.0##, 31.0## #)) (packDoubleX4# (# 32.0##, 33.0##, 34.0##, 35.0## #)) (packDoubleX4# (# 36.0##, 37.0##, 38.0##, 39.0## #)) (packDoubleX4# (# 40.0##, 41.0##, 42.0##, 43.0## #)) (packDoubleX4# (# 44.0##, 45.0##, 46.0##, 47.0## #)) (packDoubleX4# (# 48.0##, 49.0##, 50.0##, 51.0## #)) (packDoubleX4# (# 52.0##, 53.0##, 54.0##, 55.0## #)) (packDoubleX4# (# 56.0##, 57.0##, 58.0##, 59.0## #)) (packDoubleX4# (# 60.0##, 61.0##, 62.0##, 63.0## #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Double where
  indexByteArraySIMD# ba i = MkDoubleX64WithVec256 (indexDoubleArrayAsDoubleX4# ba i) (indexDoubleArrayAsDoubleX4# ba (i +# 4#)) (indexDoubleArrayAsDoubleX4# ba (i +# 8#)) (indexDoubleArrayAsDoubleX4# ba (i +# 12#)) (indexDoubleArrayAsDoubleX4# ba (i +# 16#)) (indexDoubleArrayAsDoubleX4# ba (i +# 20#)) (indexDoubleArrayAsDoubleX4# ba (i +# 24#)) (indexDoubleArrayAsDoubleX4# ba (i +# 28#)) (indexDoubleArrayAsDoubleX4# ba (i +# 32#)) (indexDoubleArrayAsDoubleX4# ba (i +# 36#)) (indexDoubleArrayAsDoubleX4# ba (i +# 40#)) (indexDoubleArrayAsDoubleX4# ba (i +# 44#)) (indexDoubleArrayAsDoubleX4# ba (i +# 48#)) (indexDoubleArrayAsDoubleX4# ba (i +# 52#)) (indexDoubleArrayAsDoubleX4# ba (i +# 56#)) (indexDoubleArrayAsDoubleX4# ba (i +# 60#))
  readByteArraySIMD# mba i s0 = case readDoubleArrayAsDoubleX4# mba i s0 of (# s1, v0 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 4#) s1 of (# s2, v1 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 8#) s2 of (# s3, v2 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 12#) s3 of (# s4, v3 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 16#) s4 of (# s5, v4 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 20#) s5 of (# s6, v5 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 24#) s6 of (# s7, v6 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 28#) s7 of (# s8, v7 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 32#) s8 of (# s9, v8 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 36#) s9 of (# s10, v9 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 40#) s10 of (# s11, v10 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 44#) s11 of (# s12, v11 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 48#) s12 of (# s13, v12 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 52#) s13 of (# s14, v13 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 56#) s14 of (# s15, v14 #) -> case readDoubleArrayAsDoubleX4# mba (i +# 60#) s15 of (# s16, v15 #) -> (# s16, MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 #)
  writeByteArraySIMD# mba i (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) s0 = case writeDoubleArrayAsDoubleX4# mba i v0 s0 of s1 -> case writeDoubleArrayAsDoubleX4# mba (i +# 4#) v1 s1 of s2 -> case writeDoubleArrayAsDoubleX4# mba (i +# 8#) v2 s2 of s3 -> case writeDoubleArrayAsDoubleX4# mba (i +# 12#) v3 s3 of s4 -> case writeDoubleArrayAsDoubleX4# mba (i +# 16#) v4 s4 of s5 -> case writeDoubleArrayAsDoubleX4# mba (i +# 20#) v5 s5 of s6 -> case writeDoubleArrayAsDoubleX4# mba (i +# 24#) v6 s6 of s7 -> case writeDoubleArrayAsDoubleX4# mba (i +# 28#) v7 s7 of s8 -> case writeDoubleArrayAsDoubleX4# mba (i +# 32#) v8 s8 of s9 -> case writeDoubleArrayAsDoubleX4# mba (i +# 36#) v9 s9 of s10 -> case writeDoubleArrayAsDoubleX4# mba (i +# 40#) v10 s10 of s11 -> case writeDoubleArrayAsDoubleX4# mba (i +# 44#) v11 s11 of s12 -> case writeDoubleArrayAsDoubleX4# mba (i +# 48#) v12 s12 of s13 -> case writeDoubleArrayAsDoubleX4# mba (i +# 52#) v13 s13 of s14 -> case writeDoubleArrayAsDoubleX4# mba (i +# 56#) v14 s14 of s15 -> writeDoubleArrayAsDoubleX4# mba (i +# 60#) v15 s15
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Double where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readDoubleOffAddrAsDoubleX4# addr i s0 of (# s1, v0 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 4#) s1 of (# s2, v1 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 8#) s2 of (# s3, v2 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 12#) s3 of (# s4, v3 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 16#) s4 of (# s5, v4 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 20#) s5 of (# s6, v5 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 24#) s6 of (# s7, v6 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 28#) s7 of (# s8, v7 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 32#) s8 of (# s9, v8 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 36#) s9 of (# s10, v9 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 40#) s10 of (# s11, v10 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 44#) s11 of (# s12, v11 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 48#) s12 of (# s13, v12 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 52#) s13 of (# s14, v13 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 56#) s14 of (# s15, v14 #) -> case readDoubleOffAddrAsDoubleX4# addr (i +# 60#) s15 of (# s16, v15 #) -> (# s16, MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkDoubleX64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = IO (\s0 -> case writeDoubleOffAddrAsDoubleX4# addr i v0 s0 of s1 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 4#) v1 s1 of s2 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 8#) v2 s2 of s3 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 12#) v3 s3 of s4 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 16#) v4 s4 of s5 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 20#) v5 s5 of s6 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 24#) v6 s6 of s7 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 28#) v7 s7 of s8 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 32#) v8 s8 of s9 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 36#) v9 s9 of s10 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 40#) v10 s10 of s11 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 44#) v11 s11 of s12 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 48#) v12 s12 of s13 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 52#) v13 s13 of s14 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 56#) v14 s14 of s15 -> case writeDoubleOffAddrAsDoubleX4# addr (i +# 60#) v15 s15 of s16 -> (# s16, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
instance ImplementationDescription X64 where
  implementationDescription _ = "X64;maxBits=256"
data instance X64 Int8 = MkInt8X64WithVec256 Int8X32# Int8X32#
instance PackX64 X64 Int8 where
  mkX64 (I8# x0) (I8# x1) (I8# x2) (I8# x3) (I8# x4) (I8# x5) (I8# x6) (I8# x7) (I8# x8) (I8# x9) (I8# x10) (I8# x11) (I8# x12) (I8# x13) (I8# x14) (I8# x15) (I8# x16) (I8# x17) (I8# x18) (I8# x19) (I8# x20) (I8# x21) (I8# x22) (I8# x23) (I8# x24) (I8# x25) (I8# x26) (I8# x27) (I8# x28) (I8# x29) (I8# x30) (I8# x31) (I8# x32) (I8# x33) (I8# x34) (I8# x35) (I8# x36) (I8# x37) (I8# x38) (I8# x39) (I8# x40) (I8# x41) (I8# x42) (I8# x43) (I8# x44) (I8# x45) (I8# x46) (I8# x47) (I8# x48) (I8# x49) (I8# x50) (I8# x51) (I8# x52) (I8# x53) (I8# x54) (I8# x55) (I8# x56) (I8# x57) (I8# x58) (I8# x59) (I8# x60) (I8# x61) (I8# x62) (I8# x63) = MkInt8X64WithVec256 (packInt8X32# (# x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31 #)) (packInt8X32# (# x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47, x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63 #))
  unpackX64 (MkInt8X64WithVec256 v0 v1) = case unpackInt8X32# v0 of (# x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31 #) -> case unpackInt8X32# v1 of (# x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47, x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63 #) -> (I8# x0, I8# x1, I8# x2, I8# x3, I8# x4, I8# x5, I8# x6, I8# x7, I8# x8, I8# x9, I8# x10, I8# x11, I8# x12, I8# x13, I8# x14, I8# x15, I8# x16, I8# x17, I8# x18, I8# x19, I8# x20, I8# x21, I8# x22, I8# x23, I8# x24, I8# x25, I8# x26, I8# x27, I8# x28, I8# x29, I8# x30, I8# x31, I8# x32, I8# x33, I8# x34, I8# x35, I8# x36, I8# x37, I8# x38, I8# x39, I8# x40, I8# x41, I8# x42, I8# x43, I8# x44, I8# x45, I8# x46, I8# x47, I8# x48, I8# x49, I8# x50, I8# x51, I8# x52, I8# x53, I8# x54, I8# x55, I8# x56, I8# x57, I8# x58, I8# x59, I8# x60, I8# x61, I8# x62, I8# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Int8 where
  broadcast (I8# x) = let !v = broadcastInt8X32# x in MkInt8X64WithVec256 v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Int8 where
  selectF (MkBoolX64 !cond) (MkInt8X64WithVec256 x0 x1) (MkInt8X64WithVec256 y0 y1) = MkInt8X64WithVec256 (selectInt8X32# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectInt8X32# (fromIntegral $ cond `unsafeShiftR` 32) x1 y1)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany Int8X32# [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Int8X32# [i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Int8 where
  unaryShuffle (MkInt8X64WithVec256 x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkInt8X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany Int8X32# [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Int8X32# [i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Int8 where
  binaryShuffle (MkInt8X64WithVec256 x0 x1) (MkInt8X64WithVec256 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt8X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Int8 where
  eqF (MkInt8X64WithVec256 u0 u1) (MkInt8X64WithVec256 v0 v1) = MkBoolX64 $ (fromIntegral (eqInt8X32# u0 v0)) .|. (fromIntegral (eqInt8X32# u1 v1) `unsafeShiftL` 32)
  {-# INLINE eqF #-}
instance OrderedF X64 Int8 where
  ltF (MkInt8X64WithVec256 u0 u1) (MkInt8X64WithVec256 v0 v1) = MkBoolX64 $ (fromIntegral (ltInt8X32# u0 v0)) .|. (fromIntegral (ltInt8X32# u1 v1) `unsafeShiftL` 32)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Int8) where
  type MinMaxIsCompatibleWithOrd (X64 Int8) = ()
  min (MkInt8X64WithVec256 u0 u1) (MkInt8X64WithVec256 v0 v1) = MkInt8X64WithVec256 (minInt8X32# u0 v0) (minInt8X32# u1 v1)
  max (MkInt8X64WithVec256 u0 u1) (MkInt8X64WithVec256 v0 v1) = MkInt8X64WithVec256 (maxInt8X32# u0 v0) (maxInt8X32# u1 v1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X64 Int8 where
  plusF (MkInt8X64WithVec256 u0 u1) (MkInt8X64WithVec256 v0 v1) = MkInt8X64WithVec256 (plusInt8X32# u0 v0) (plusInt8X32# u1 v1)
  minusF (MkInt8X64WithVec256 u0 u1) (MkInt8X64WithVec256 v0 v1) = MkInt8X64WithVec256 (minusInt8X32# u0 v0) (minusInt8X32# u1 v1)
  timesF (MkInt8X64WithVec256 u0 u1) (MkInt8X64WithVec256 v0 v1) = MkInt8X64WithVec256 (timesInt8X32# u0 v0) (timesInt8X32# u1 v1)
  negateF (MkInt8X64WithVec256 u0 u1) = MkInt8X64WithVec256 (negateInt8X32# u0) (negateInt8X32# u1)
  absF (MkInt8X64WithVec256 u0 u1) = MkInt8X64WithVec256 (absInt8X32# u0) (absInt8X32# u1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance Boolean (X64 Int8) where
  (MkInt8X64WithVec256 u0 u1) .&. (MkInt8X64WithVec256 v0 v1) = MkInt8X64WithVec256 (andInt8X32# u0 v0) (andInt8X32# u1 v1)
  (MkInt8X64WithVec256 u0 u1) .|. (MkInt8X64WithVec256 v0 v1) = MkInt8X64WithVec256 (orInt8X32# u0 v0) (orInt8X32# u1 v1)
  xor (MkInt8X64WithVec256 u0 u1) (MkInt8X64WithVec256 v0 v1) = MkInt8X64WithVec256 (xorInt8X32# u0 v0) (xorInt8X32# u1 v1)
  complement (MkInt8X64WithVec256 u0 u1) = MkInt8X64WithVec256 (complementInt8X32# u0) (complementInt8X32# u1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X64 Int8) where
  shiftL (MkInt8X64WithVec256 u0 u1) (I# i) = MkInt8X64WithVec256 (shiftLInt8X32# u0 i) (shiftLInt8X32# u1 i)
  shiftR (MkInt8X64WithVec256 u0 u1) (I# i) = MkInt8X64WithVec256 (shiftRInt8X32# u0 i) (shiftRInt8X32# u1 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X64 Int8 where
  enumFromZero = MkInt8X64WithVec256 (packInt8X32# (# 0#Int8, 1#Int8, 2#Int8, 3#Int8, 4#Int8, 5#Int8, 6#Int8, 7#Int8, 8#Int8, 9#Int8, 10#Int8, 11#Int8, 12#Int8, 13#Int8, 14#Int8, 15#Int8, 16#Int8, 17#Int8, 18#Int8, 19#Int8, 20#Int8, 21#Int8, 22#Int8, 23#Int8, 24#Int8, 25#Int8, 26#Int8, 27#Int8, 28#Int8, 29#Int8, 30#Int8, 31#Int8 #)) (packInt8X32# (# 32#Int8, 33#Int8, 34#Int8, 35#Int8, 36#Int8, 37#Int8, 38#Int8, 39#Int8, 40#Int8, 41#Int8, 42#Int8, 43#Int8, 44#Int8, 45#Int8, 46#Int8, 47#Int8, 48#Int8, 49#Int8, 50#Int8, 51#Int8, 52#Int8, 53#Int8, 54#Int8, 55#Int8, 56#Int8, 57#Int8, 58#Int8, 59#Int8, 60#Int8, 61#Int8, 62#Int8, 63#Int8 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Int8 where
  indexByteArraySIMD# ba i = MkInt8X64WithVec256 (indexInt8ArrayAsInt8X32# ba i) (indexInt8ArrayAsInt8X32# ba (i +# 32#))
  readByteArraySIMD# mba i s0 = case readInt8ArrayAsInt8X32# mba i s0 of (# s1, v0 #) -> case readInt8ArrayAsInt8X32# mba (i +# 32#) s1 of (# s2, v1 #) -> (# s2, MkInt8X64WithVec256 v0 v1 #)
  writeByteArraySIMD# mba i (MkInt8X64WithVec256 v0 v1) s0 = case writeInt8ArrayAsInt8X32# mba i v0 s0 of s1 -> writeInt8ArrayAsInt8X32# mba (i +# 32#) v1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Int8 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readInt8OffAddrAsInt8X32# addr i s0 of (# s1, v0 #) -> case readInt8OffAddrAsInt8X32# addr (i +# 32#) s1 of (# s2, v1 #) -> (# s2, MkInt8X64WithVec256 v0 v1 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt8X64WithVec256 v0 v1) = IO (\s0 -> case writeInt8OffAddrAsInt8X32# addr i v0 s0 of s1 -> case writeInt8OffAddrAsInt8X32# addr (i +# 32#) v1 s1 of s2 -> (# s2, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X64 Int16 = MkInt16X64WithVec256 Int16X16# Int16X16# Int16X16# Int16X16#
instance PackX64 X64 Int16 where
  mkX64 (I16# x0) (I16# x1) (I16# x2) (I16# x3) (I16# x4) (I16# x5) (I16# x6) (I16# x7) (I16# x8) (I16# x9) (I16# x10) (I16# x11) (I16# x12) (I16# x13) (I16# x14) (I16# x15) (I16# x16) (I16# x17) (I16# x18) (I16# x19) (I16# x20) (I16# x21) (I16# x22) (I16# x23) (I16# x24) (I16# x25) (I16# x26) (I16# x27) (I16# x28) (I16# x29) (I16# x30) (I16# x31) (I16# x32) (I16# x33) (I16# x34) (I16# x35) (I16# x36) (I16# x37) (I16# x38) (I16# x39) (I16# x40) (I16# x41) (I16# x42) (I16# x43) (I16# x44) (I16# x45) (I16# x46) (I16# x47) (I16# x48) (I16# x49) (I16# x50) (I16# x51) (I16# x52) (I16# x53) (I16# x54) (I16# x55) (I16# x56) (I16# x57) (I16# x58) (I16# x59) (I16# x60) (I16# x61) (I16# x62) (I16# x63) = MkInt16X64WithVec256 (packInt16X16# (# x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15 #)) (packInt16X16# (# x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31 #)) (packInt16X16# (# x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47 #)) (packInt16X16# (# x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63 #))
  unpackX64 (MkInt16X64WithVec256 v0 v1 v2 v3) = case unpackInt16X16# v0 of (# x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15 #) -> case unpackInt16X16# v1 of (# x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31 #) -> case unpackInt16X16# v2 of (# x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47 #) -> case unpackInt16X16# v3 of (# x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63 #) -> (I16# x0, I16# x1, I16# x2, I16# x3, I16# x4, I16# x5, I16# x6, I16# x7, I16# x8, I16# x9, I16# x10, I16# x11, I16# x12, I16# x13, I16# x14, I16# x15, I16# x16, I16# x17, I16# x18, I16# x19, I16# x20, I16# x21, I16# x22, I16# x23, I16# x24, I16# x25, I16# x26, I16# x27, I16# x28, I16# x29, I16# x30, I16# x31, I16# x32, I16# x33, I16# x34, I16# x35, I16# x36, I16# x37, I16# x38, I16# x39, I16# x40, I16# x41, I16# x42, I16# x43, I16# x44, I16# x45, I16# x46, I16# x47, I16# x48, I16# x49, I16# x50, I16# x51, I16# x52, I16# x53, I16# x54, I16# x55, I16# x56, I16# x57, I16# x58, I16# x59, I16# x60, I16# x61, I16# x62, I16# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Int16 where
  broadcast (I16# x) = let !v = broadcastInt16X16# x in MkInt16X64WithVec256 v v v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Int16 where
  selectF (MkBoolX64 !cond) (MkInt16X64WithVec256 x0 x1 x2 x3) (MkInt16X64WithVec256 y0 y1 y2 y3) = MkInt16X64WithVec256 (selectInt16X16# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectInt16X16# (fromIntegral $ cond `unsafeShiftR` 16) x1 y1) (selectInt16X16# (fromIntegral $ cond `unsafeShiftR` 32) x2 y2) (selectInt16X16# (fromIntegral $ cond `unsafeShiftR` 48) x3 y3)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany Int16X16# [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany Int16X16# [i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Int16X16# [i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany Int16X16# [i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Int16 where
  unaryShuffle (MkInt16X64WithVec256 x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt16X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany Int16X16# [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany Int16X16# [i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Int16X16# [i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany Int16X16# [i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Int16 where
  binaryShuffle (MkInt16X64WithVec256 x0 x1 x2 x3) (MkInt16X64WithVec256 x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkInt16X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Int16 where
  eqF (MkInt16X64WithVec256 u0 u1 u2 u3) (MkInt16X64WithVec256 v0 v1 v2 v3) = MkBoolX64 $ (fromIntegral (eqInt16X16# u0 v0)) .|. (fromIntegral (eqInt16X16# u1 v1) `unsafeShiftL` 16) .|. (fromIntegral (eqInt16X16# u2 v2) `unsafeShiftL` 32) .|. (fromIntegral (eqInt16X16# u3 v3) `unsafeShiftL` 48)
  {-# INLINE eqF #-}
instance OrderedF X64 Int16 where
  ltF (MkInt16X64WithVec256 u0 u1 u2 u3) (MkInt16X64WithVec256 v0 v1 v2 v3) = MkBoolX64 $ (fromIntegral (ltInt16X16# u0 v0)) .|. (fromIntegral (ltInt16X16# u1 v1) `unsafeShiftL` 16) .|. (fromIntegral (ltInt16X16# u2 v2) `unsafeShiftL` 32) .|. (fromIntegral (ltInt16X16# u3 v3) `unsafeShiftL` 48)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Int16) where
  type MinMaxIsCompatibleWithOrd (X64 Int16) = ()
  min (MkInt16X64WithVec256 u0 u1 u2 u3) (MkInt16X64WithVec256 v0 v1 v2 v3) = MkInt16X64WithVec256 (minInt16X16# u0 v0) (minInt16X16# u1 v1) (minInt16X16# u2 v2) (minInt16X16# u3 v3)
  max (MkInt16X64WithVec256 u0 u1 u2 u3) (MkInt16X64WithVec256 v0 v1 v2 v3) = MkInt16X64WithVec256 (maxInt16X16# u0 v0) (maxInt16X16# u1 v1) (maxInt16X16# u2 v2) (maxInt16X16# u3 v3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X64 Int16 where
  plusF (MkInt16X64WithVec256 u0 u1 u2 u3) (MkInt16X64WithVec256 v0 v1 v2 v3) = MkInt16X64WithVec256 (plusInt16X16# u0 v0) (plusInt16X16# u1 v1) (plusInt16X16# u2 v2) (plusInt16X16# u3 v3)
  minusF (MkInt16X64WithVec256 u0 u1 u2 u3) (MkInt16X64WithVec256 v0 v1 v2 v3) = MkInt16X64WithVec256 (minusInt16X16# u0 v0) (minusInt16X16# u1 v1) (minusInt16X16# u2 v2) (minusInt16X16# u3 v3)
  timesF (MkInt16X64WithVec256 u0 u1 u2 u3) (MkInt16X64WithVec256 v0 v1 v2 v3) = MkInt16X64WithVec256 (timesInt16X16# u0 v0) (timesInt16X16# u1 v1) (timesInt16X16# u2 v2) (timesInt16X16# u3 v3)
  negateF (MkInt16X64WithVec256 u0 u1 u2 u3) = MkInt16X64WithVec256 (negateInt16X16# u0) (negateInt16X16# u1) (negateInt16X16# u2) (negateInt16X16# u3)
  absF (MkInt16X64WithVec256 u0 u1 u2 u3) = MkInt16X64WithVec256 (absInt16X16# u0) (absInt16X16# u1) (absInt16X16# u2) (absInt16X16# u3)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance Boolean (X64 Int16) where
  (MkInt16X64WithVec256 u0 u1 u2 u3) .&. (MkInt16X64WithVec256 v0 v1 v2 v3) = MkInt16X64WithVec256 (andInt16X16# u0 v0) (andInt16X16# u1 v1) (andInt16X16# u2 v2) (andInt16X16# u3 v3)
  (MkInt16X64WithVec256 u0 u1 u2 u3) .|. (MkInt16X64WithVec256 v0 v1 v2 v3) = MkInt16X64WithVec256 (orInt16X16# u0 v0) (orInt16X16# u1 v1) (orInt16X16# u2 v2) (orInt16X16# u3 v3)
  xor (MkInt16X64WithVec256 u0 u1 u2 u3) (MkInt16X64WithVec256 v0 v1 v2 v3) = MkInt16X64WithVec256 (xorInt16X16# u0 v0) (xorInt16X16# u1 v1) (xorInt16X16# u2 v2) (xorInt16X16# u3 v3)
  complement (MkInt16X64WithVec256 u0 u1 u2 u3) = MkInt16X64WithVec256 (complementInt16X16# u0) (complementInt16X16# u1) (complementInt16X16# u2) (complementInt16X16# u3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X64 Int16) where
  shiftL (MkInt16X64WithVec256 u0 u1 u2 u3) (I# i) = MkInt16X64WithVec256 (shiftLInt16X16# u0 i) (shiftLInt16X16# u1 i) (shiftLInt16X16# u2 i) (shiftLInt16X16# u3 i)
  shiftR (MkInt16X64WithVec256 u0 u1 u2 u3) (I# i) = MkInt16X64WithVec256 (shiftRInt16X16# u0 i) (shiftRInt16X16# u1 i) (shiftRInt16X16# u2 i) (shiftRInt16X16# u3 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X64 Int16 where
  enumFromZero = MkInt16X64WithVec256 (packInt16X16# (# 0#Int16, 1#Int16, 2#Int16, 3#Int16, 4#Int16, 5#Int16, 6#Int16, 7#Int16, 8#Int16, 9#Int16, 10#Int16, 11#Int16, 12#Int16, 13#Int16, 14#Int16, 15#Int16 #)) (packInt16X16# (# 16#Int16, 17#Int16, 18#Int16, 19#Int16, 20#Int16, 21#Int16, 22#Int16, 23#Int16, 24#Int16, 25#Int16, 26#Int16, 27#Int16, 28#Int16, 29#Int16, 30#Int16, 31#Int16 #)) (packInt16X16# (# 32#Int16, 33#Int16, 34#Int16, 35#Int16, 36#Int16, 37#Int16, 38#Int16, 39#Int16, 40#Int16, 41#Int16, 42#Int16, 43#Int16, 44#Int16, 45#Int16, 46#Int16, 47#Int16 #)) (packInt16X16# (# 48#Int16, 49#Int16, 50#Int16, 51#Int16, 52#Int16, 53#Int16, 54#Int16, 55#Int16, 56#Int16, 57#Int16, 58#Int16, 59#Int16, 60#Int16, 61#Int16, 62#Int16, 63#Int16 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Int16 where
  indexByteArraySIMD# ba i = MkInt16X64WithVec256 (indexInt16ArrayAsInt16X16# ba i) (indexInt16ArrayAsInt16X16# ba (i +# 16#)) (indexInt16ArrayAsInt16X16# ba (i +# 32#)) (indexInt16ArrayAsInt16X16# ba (i +# 48#))
  readByteArraySIMD# mba i s0 = case readInt16ArrayAsInt16X16# mba i s0 of (# s1, v0 #) -> case readInt16ArrayAsInt16X16# mba (i +# 16#) s1 of (# s2, v1 #) -> case readInt16ArrayAsInt16X16# mba (i +# 32#) s2 of (# s3, v2 #) -> case readInt16ArrayAsInt16X16# mba (i +# 48#) s3 of (# s4, v3 #) -> (# s4, MkInt16X64WithVec256 v0 v1 v2 v3 #)
  writeByteArraySIMD# mba i (MkInt16X64WithVec256 v0 v1 v2 v3) s0 = case writeInt16ArrayAsInt16X16# mba i v0 s0 of s1 -> case writeInt16ArrayAsInt16X16# mba (i +# 16#) v1 s1 of s2 -> case writeInt16ArrayAsInt16X16# mba (i +# 32#) v2 s2 of s3 -> writeInt16ArrayAsInt16X16# mba (i +# 48#) v3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Int16 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readInt16OffAddrAsInt16X16# addr i s0 of (# s1, v0 #) -> case readInt16OffAddrAsInt16X16# addr (i +# 16#) s1 of (# s2, v1 #) -> case readInt16OffAddrAsInt16X16# addr (i +# 32#) s2 of (# s3, v2 #) -> case readInt16OffAddrAsInt16X16# addr (i +# 48#) s3 of (# s4, v3 #) -> (# s4, MkInt16X64WithVec256 v0 v1 v2 v3 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt16X64WithVec256 v0 v1 v2 v3) = IO (\s0 -> case writeInt16OffAddrAsInt16X16# addr i v0 s0 of s1 -> case writeInt16OffAddrAsInt16X16# addr (i +# 16#) v1 s1 of s2 -> case writeInt16OffAddrAsInt16X16# addr (i +# 32#) v2 s2 of s3 -> case writeInt16OffAddrAsInt16X16# addr (i +# 48#) v3 s3 of s4 -> (# s4, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X64 Int32 = MkInt32X64WithVec256 Int32X8# Int32X8# Int32X8# Int32X8# Int32X8# Int32X8# Int32X8# Int32X8#
instance PackX64 X64 Int32 where
  mkX64 (I32# x0) (I32# x1) (I32# x2) (I32# x3) (I32# x4) (I32# x5) (I32# x6) (I32# x7) (I32# x8) (I32# x9) (I32# x10) (I32# x11) (I32# x12) (I32# x13) (I32# x14) (I32# x15) (I32# x16) (I32# x17) (I32# x18) (I32# x19) (I32# x20) (I32# x21) (I32# x22) (I32# x23) (I32# x24) (I32# x25) (I32# x26) (I32# x27) (I32# x28) (I32# x29) (I32# x30) (I32# x31) (I32# x32) (I32# x33) (I32# x34) (I32# x35) (I32# x36) (I32# x37) (I32# x38) (I32# x39) (I32# x40) (I32# x41) (I32# x42) (I32# x43) (I32# x44) (I32# x45) (I32# x46) (I32# x47) (I32# x48) (I32# x49) (I32# x50) (I32# x51) (I32# x52) (I32# x53) (I32# x54) (I32# x55) (I32# x56) (I32# x57) (I32# x58) (I32# x59) (I32# x60) (I32# x61) (I32# x62) (I32# x63) = MkInt32X64WithVec256 (packInt32X8# (# x0, x1, x2, x3, x4, x5, x6, x7 #)) (packInt32X8# (# x8, x9, x10, x11, x12, x13, x14, x15 #)) (packInt32X8# (# x16, x17, x18, x19, x20, x21, x22, x23 #)) (packInt32X8# (# x24, x25, x26, x27, x28, x29, x30, x31 #)) (packInt32X8# (# x32, x33, x34, x35, x36, x37, x38, x39 #)) (packInt32X8# (# x40, x41, x42, x43, x44, x45, x46, x47 #)) (packInt32X8# (# x48, x49, x50, x51, x52, x53, x54, x55 #)) (packInt32X8# (# x56, x57, x58, x59, x60, x61, x62, x63 #))
  unpackX64 (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = case unpackInt32X8# v0 of (# x0, x1, x2, x3, x4, x5, x6, x7 #) -> case unpackInt32X8# v1 of (# x8, x9, x10, x11, x12, x13, x14, x15 #) -> case unpackInt32X8# v2 of (# x16, x17, x18, x19, x20, x21, x22, x23 #) -> case unpackInt32X8# v3 of (# x24, x25, x26, x27, x28, x29, x30, x31 #) -> case unpackInt32X8# v4 of (# x32, x33, x34, x35, x36, x37, x38, x39 #) -> case unpackInt32X8# v5 of (# x40, x41, x42, x43, x44, x45, x46, x47 #) -> case unpackInt32X8# v6 of (# x48, x49, x50, x51, x52, x53, x54, x55 #) -> case unpackInt32X8# v7 of (# x56, x57, x58, x59, x60, x61, x62, x63 #) -> (I32# x0, I32# x1, I32# x2, I32# x3, I32# x4, I32# x5, I32# x6, I32# x7, I32# x8, I32# x9, I32# x10, I32# x11, I32# x12, I32# x13, I32# x14, I32# x15, I32# x16, I32# x17, I32# x18, I32# x19, I32# x20, I32# x21, I32# x22, I32# x23, I32# x24, I32# x25, I32# x26, I32# x27, I32# x28, I32# x29, I32# x30, I32# x31, I32# x32, I32# x33, I32# x34, I32# x35, I32# x36, I32# x37, I32# x38, I32# x39, I32# x40, I32# x41, I32# x42, I32# x43, I32# x44, I32# x45, I32# x46, I32# x47, I32# x48, I32# x49, I32# x50, I32# x51, I32# x52, I32# x53, I32# x54, I32# x55, I32# x56, I32# x57, I32# x58, I32# x59, I32# x60, I32# x61, I32# x62, I32# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Int32 where
  broadcast (I32# x) = let !v = broadcastInt32X8# x in MkInt32X64WithVec256 v v v v v v v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Int32 where
  selectF (MkBoolX64 !cond) (MkInt32X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) (MkInt32X64WithVec256 y0 y1 y2 y3 y4 y5 y6 y7) = MkInt32X64WithVec256 (selectInt32X8# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectInt32X8# (fromIntegral $ cond `unsafeShiftR` 8) x1 y1) (selectInt32X8# (fromIntegral $ cond `unsafeShiftR` 16) x2 y2) (selectInt32X8# (fromIntegral $ cond `unsafeShiftR` 24) x3 y3) (selectInt32X8# (fromIntegral $ cond `unsafeShiftR` 32) x4 y4) (selectInt32X8# (fromIntegral $ cond `unsafeShiftR` 40) x5 y5) (selectInt32X8# (fromIntegral $ cond `unsafeShiftR` 48) x6 y6) (selectInt32X8# (fromIntegral $ cond `unsafeShiftR` 56) x7 y7)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany Int32X8# [i0, i1, i2, i3, i4, i5, i6, i7], ShuffleMany Int32X8# [i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany Int32X8# [i16, i17, i18, i19, i20, i21, i22, i23], ShuffleMany Int32X8# [i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Int32X8# [i32, i33, i34, i35, i36, i37, i38, i39], ShuffleMany Int32X8# [i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany Int32X8# [i48, i49, i50, i51, i52, i53, i54, i55], ShuffleMany Int32X8# [i56, i57, i58, i59, i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Int32 where
  unaryShuffle (MkInt32X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkInt32X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany Int32X8# [i0, i1, i2, i3, i4, i5, i6, i7], ShuffleMany Int32X8# [i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany Int32X8# [i16, i17, i18, i19, i20, i21, i22, i23], ShuffleMany Int32X8# [i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Int32X8# [i32, i33, i34, i35, i36, i37, i38, i39], ShuffleMany Int32X8# [i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany Int32X8# [i48, i49, i50, i51, i52, i53, i54, i55], ShuffleMany Int32X8# [i56, i57, i58, i59, i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Int32 where
  binaryShuffle (MkInt32X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) (MkInt32X64WithVec256 x8 x9 x10 x11 x12 x13 x14 x15) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; _ -> x15 } } in MkInt32X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Int32 where
  eqF (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (eqInt32X8# u0 v0)) .|. (fromIntegral (eqInt32X8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (eqInt32X8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (eqInt32X8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (eqInt32X8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (eqInt32X8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (eqInt32X8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (eqInt32X8# u7 v7) `unsafeShiftL` 56)
  {-# INLINE eqF #-}
instance OrderedF X64 Int32 where
  ltF (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (ltInt32X8# u0 v0)) .|. (fromIntegral (ltInt32X8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (ltInt32X8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (ltInt32X8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (ltInt32X8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (ltInt32X8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (ltInt32X8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (ltInt32X8# u7 v7) `unsafeShiftL` 56)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Int32) where
  type MinMaxIsCompatibleWithOrd (X64 Int32) = ()
  min (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkInt32X64WithVec256 (minInt32X8# u0 v0) (minInt32X8# u1 v1) (minInt32X8# u2 v2) (minInt32X8# u3 v3) (minInt32X8# u4 v4) (minInt32X8# u5 v5) (minInt32X8# u6 v6) (minInt32X8# u7 v7)
  max (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkInt32X64WithVec256 (maxInt32X8# u0 v0) (maxInt32X8# u1 v1) (maxInt32X8# u2 v2) (maxInt32X8# u3 v3) (maxInt32X8# u4 v4) (maxInt32X8# u5 v5) (maxInt32X8# u6 v6) (maxInt32X8# u7 v7)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X64 Int32 where
  plusF (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkInt32X64WithVec256 (plusInt32X8# u0 v0) (plusInt32X8# u1 v1) (plusInt32X8# u2 v2) (plusInt32X8# u3 v3) (plusInt32X8# u4 v4) (plusInt32X8# u5 v5) (plusInt32X8# u6 v6) (plusInt32X8# u7 v7)
  minusF (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkInt32X64WithVec256 (minusInt32X8# u0 v0) (minusInt32X8# u1 v1) (minusInt32X8# u2 v2) (minusInt32X8# u3 v3) (minusInt32X8# u4 v4) (minusInt32X8# u5 v5) (minusInt32X8# u6 v6) (minusInt32X8# u7 v7)
  timesF (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkInt32X64WithVec256 (timesInt32X8# u0 v0) (timesInt32X8# u1 v1) (timesInt32X8# u2 v2) (timesInt32X8# u3 v3) (timesInt32X8# u4 v4) (timesInt32X8# u5 v5) (timesInt32X8# u6 v6) (timesInt32X8# u7 v7)
  negateF (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) = MkInt32X64WithVec256 (negateInt32X8# u0) (negateInt32X8# u1) (negateInt32X8# u2) (negateInt32X8# u3) (negateInt32X8# u4) (negateInt32X8# u5) (negateInt32X8# u6) (negateInt32X8# u7)
  absF (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) = MkInt32X64WithVec256 (absInt32X8# u0) (absInt32X8# u1) (absInt32X8# u2) (absInt32X8# u3) (absInt32X8# u4) (absInt32X8# u5) (absInt32X8# u6) (absInt32X8# u7)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance Boolean (X64 Int32) where
  (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) .&. (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkInt32X64WithVec256 (andInt32X8# u0 v0) (andInt32X8# u1 v1) (andInt32X8# u2 v2) (andInt32X8# u3 v3) (andInt32X8# u4 v4) (andInt32X8# u5 v5) (andInt32X8# u6 v6) (andInt32X8# u7 v7)
  (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) .|. (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkInt32X64WithVec256 (orInt32X8# u0 v0) (orInt32X8# u1 v1) (orInt32X8# u2 v2) (orInt32X8# u3 v3) (orInt32X8# u4 v4) (orInt32X8# u5 v5) (orInt32X8# u6 v6) (orInt32X8# u7 v7)
  xor (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkInt32X64WithVec256 (xorInt32X8# u0 v0) (xorInt32X8# u1 v1) (xorInt32X8# u2 v2) (xorInt32X8# u3 v3) (xorInt32X8# u4 v4) (xorInt32X8# u5 v5) (xorInt32X8# u6 v6) (xorInt32X8# u7 v7)
  complement (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) = MkInt32X64WithVec256 (complementInt32X8# u0) (complementInt32X8# u1) (complementInt32X8# u2) (complementInt32X8# u3) (complementInt32X8# u4) (complementInt32X8# u5) (complementInt32X8# u6) (complementInt32X8# u7)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X64 Int32) where
  shiftL (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (I# i) = MkInt32X64WithVec256 (shiftLInt32X8# u0 i) (shiftLInt32X8# u1 i) (shiftLInt32X8# u2 i) (shiftLInt32X8# u3 i) (shiftLInt32X8# u4 i) (shiftLInt32X8# u5 i) (shiftLInt32X8# u6 i) (shiftLInt32X8# u7 i)
  shiftR (MkInt32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (I# i) = MkInt32X64WithVec256 (shiftRInt32X8# u0 i) (shiftRInt32X8# u1 i) (shiftRInt32X8# u2 i) (shiftRInt32X8# u3 i) (shiftRInt32X8# u4 i) (shiftRInt32X8# u5 i) (shiftRInt32X8# u6 i) (shiftRInt32X8# u7 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X64 Int32 where
  enumFromZero = MkInt32X64WithVec256 (packInt32X8# (# 0#Int32, 1#Int32, 2#Int32, 3#Int32, 4#Int32, 5#Int32, 6#Int32, 7#Int32 #)) (packInt32X8# (# 8#Int32, 9#Int32, 10#Int32, 11#Int32, 12#Int32, 13#Int32, 14#Int32, 15#Int32 #)) (packInt32X8# (# 16#Int32, 17#Int32, 18#Int32, 19#Int32, 20#Int32, 21#Int32, 22#Int32, 23#Int32 #)) (packInt32X8# (# 24#Int32, 25#Int32, 26#Int32, 27#Int32, 28#Int32, 29#Int32, 30#Int32, 31#Int32 #)) (packInt32X8# (# 32#Int32, 33#Int32, 34#Int32, 35#Int32, 36#Int32, 37#Int32, 38#Int32, 39#Int32 #)) (packInt32X8# (# 40#Int32, 41#Int32, 42#Int32, 43#Int32, 44#Int32, 45#Int32, 46#Int32, 47#Int32 #)) (packInt32X8# (# 48#Int32, 49#Int32, 50#Int32, 51#Int32, 52#Int32, 53#Int32, 54#Int32, 55#Int32 #)) (packInt32X8# (# 56#Int32, 57#Int32, 58#Int32, 59#Int32, 60#Int32, 61#Int32, 62#Int32, 63#Int32 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Int32 where
  indexByteArraySIMD# ba i = MkInt32X64WithVec256 (indexInt32ArrayAsInt32X8# ba i) (indexInt32ArrayAsInt32X8# ba (i +# 8#)) (indexInt32ArrayAsInt32X8# ba (i +# 16#)) (indexInt32ArrayAsInt32X8# ba (i +# 24#)) (indexInt32ArrayAsInt32X8# ba (i +# 32#)) (indexInt32ArrayAsInt32X8# ba (i +# 40#)) (indexInt32ArrayAsInt32X8# ba (i +# 48#)) (indexInt32ArrayAsInt32X8# ba (i +# 56#))
  readByteArraySIMD# mba i s0 = case readInt32ArrayAsInt32X8# mba i s0 of (# s1, v0 #) -> case readInt32ArrayAsInt32X8# mba (i +# 8#) s1 of (# s2, v1 #) -> case readInt32ArrayAsInt32X8# mba (i +# 16#) s2 of (# s3, v2 #) -> case readInt32ArrayAsInt32X8# mba (i +# 24#) s3 of (# s4, v3 #) -> case readInt32ArrayAsInt32X8# mba (i +# 32#) s4 of (# s5, v4 #) -> case readInt32ArrayAsInt32X8# mba (i +# 40#) s5 of (# s6, v5 #) -> case readInt32ArrayAsInt32X8# mba (i +# 48#) s6 of (# s7, v6 #) -> case readInt32ArrayAsInt32X8# mba (i +# 56#) s7 of (# s8, v7 #) -> (# s8, MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 #)
  writeByteArraySIMD# mba i (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) s0 = case writeInt32ArrayAsInt32X8# mba i v0 s0 of s1 -> case writeInt32ArrayAsInt32X8# mba (i +# 8#) v1 s1 of s2 -> case writeInt32ArrayAsInt32X8# mba (i +# 16#) v2 s2 of s3 -> case writeInt32ArrayAsInt32X8# mba (i +# 24#) v3 s3 of s4 -> case writeInt32ArrayAsInt32X8# mba (i +# 32#) v4 s4 of s5 -> case writeInt32ArrayAsInt32X8# mba (i +# 40#) v5 s5 of s6 -> case writeInt32ArrayAsInt32X8# mba (i +# 48#) v6 s6 of s7 -> writeInt32ArrayAsInt32X8# mba (i +# 56#) v7 s7
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Int32 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readInt32OffAddrAsInt32X8# addr i s0 of (# s1, v0 #) -> case readInt32OffAddrAsInt32X8# addr (i +# 8#) s1 of (# s2, v1 #) -> case readInt32OffAddrAsInt32X8# addr (i +# 16#) s2 of (# s3, v2 #) -> case readInt32OffAddrAsInt32X8# addr (i +# 24#) s3 of (# s4, v3 #) -> case readInt32OffAddrAsInt32X8# addr (i +# 32#) s4 of (# s5, v4 #) -> case readInt32OffAddrAsInt32X8# addr (i +# 40#) s5 of (# s6, v5 #) -> case readInt32OffAddrAsInt32X8# addr (i +# 48#) s6 of (# s7, v6 #) -> case readInt32OffAddrAsInt32X8# addr (i +# 56#) s7 of (# s8, v7 #) -> (# s8, MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = IO (\s0 -> case writeInt32OffAddrAsInt32X8# addr i v0 s0 of s1 -> case writeInt32OffAddrAsInt32X8# addr (i +# 8#) v1 s1 of s2 -> case writeInt32OffAddrAsInt32X8# addr (i +# 16#) v2 s2 of s3 -> case writeInt32OffAddrAsInt32X8# addr (i +# 24#) v3 s3 of s4 -> case writeInt32OffAddrAsInt32X8# addr (i +# 32#) v4 s4 of s5 -> case writeInt32OffAddrAsInt32X8# addr (i +# 40#) v5 s5 of s6 -> case writeInt32OffAddrAsInt32X8# addr (i +# 48#) v6 s6 of s7 -> case writeInt32OffAddrAsInt32X8# addr (i +# 56#) v7 s7 of s8 -> (# s8, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X64 Int64 = MkInt64X64WithVec256 Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4# Int64X4#
instance PackX64 X64 Int64 where
  mkX64 (I64# x0) (I64# x1) (I64# x2) (I64# x3) (I64# x4) (I64# x5) (I64# x6) (I64# x7) (I64# x8) (I64# x9) (I64# x10) (I64# x11) (I64# x12) (I64# x13) (I64# x14) (I64# x15) (I64# x16) (I64# x17) (I64# x18) (I64# x19) (I64# x20) (I64# x21) (I64# x22) (I64# x23) (I64# x24) (I64# x25) (I64# x26) (I64# x27) (I64# x28) (I64# x29) (I64# x30) (I64# x31) (I64# x32) (I64# x33) (I64# x34) (I64# x35) (I64# x36) (I64# x37) (I64# x38) (I64# x39) (I64# x40) (I64# x41) (I64# x42) (I64# x43) (I64# x44) (I64# x45) (I64# x46) (I64# x47) (I64# x48) (I64# x49) (I64# x50) (I64# x51) (I64# x52) (I64# x53) (I64# x54) (I64# x55) (I64# x56) (I64# x57) (I64# x58) (I64# x59) (I64# x60) (I64# x61) (I64# x62) (I64# x63) = MkInt64X64WithVec256 (packInt64X4# (# x0, x1, x2, x3 #)) (packInt64X4# (# x4, x5, x6, x7 #)) (packInt64X4# (# x8, x9, x10, x11 #)) (packInt64X4# (# x12, x13, x14, x15 #)) (packInt64X4# (# x16, x17, x18, x19 #)) (packInt64X4# (# x20, x21, x22, x23 #)) (packInt64X4# (# x24, x25, x26, x27 #)) (packInt64X4# (# x28, x29, x30, x31 #)) (packInt64X4# (# x32, x33, x34, x35 #)) (packInt64X4# (# x36, x37, x38, x39 #)) (packInt64X4# (# x40, x41, x42, x43 #)) (packInt64X4# (# x44, x45, x46, x47 #)) (packInt64X4# (# x48, x49, x50, x51 #)) (packInt64X4# (# x52, x53, x54, x55 #)) (packInt64X4# (# x56, x57, x58, x59 #)) (packInt64X4# (# x60, x61, x62, x63 #))
  unpackX64 (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = case unpackInt64X4# v0 of (# x0, x1, x2, x3 #) -> case unpackInt64X4# v1 of (# x4, x5, x6, x7 #) -> case unpackInt64X4# v2 of (# x8, x9, x10, x11 #) -> case unpackInt64X4# v3 of (# x12, x13, x14, x15 #) -> case unpackInt64X4# v4 of (# x16, x17, x18, x19 #) -> case unpackInt64X4# v5 of (# x20, x21, x22, x23 #) -> case unpackInt64X4# v6 of (# x24, x25, x26, x27 #) -> case unpackInt64X4# v7 of (# x28, x29, x30, x31 #) -> case unpackInt64X4# v8 of (# x32, x33, x34, x35 #) -> case unpackInt64X4# v9 of (# x36, x37, x38, x39 #) -> case unpackInt64X4# v10 of (# x40, x41, x42, x43 #) -> case unpackInt64X4# v11 of (# x44, x45, x46, x47 #) -> case unpackInt64X4# v12 of (# x48, x49, x50, x51 #) -> case unpackInt64X4# v13 of (# x52, x53, x54, x55 #) -> case unpackInt64X4# v14 of (# x56, x57, x58, x59 #) -> case unpackInt64X4# v15 of (# x60, x61, x62, x63 #) -> (I64# x0, I64# x1, I64# x2, I64# x3, I64# x4, I64# x5, I64# x6, I64# x7, I64# x8, I64# x9, I64# x10, I64# x11, I64# x12, I64# x13, I64# x14, I64# x15, I64# x16, I64# x17, I64# x18, I64# x19, I64# x20, I64# x21, I64# x22, I64# x23, I64# x24, I64# x25, I64# x26, I64# x27, I64# x28, I64# x29, I64# x30, I64# x31, I64# x32, I64# x33, I64# x34, I64# x35, I64# x36, I64# x37, I64# x38, I64# x39, I64# x40, I64# x41, I64# x42, I64# x43, I64# x44, I64# x45, I64# x46, I64# x47, I64# x48, I64# x49, I64# x50, I64# x51, I64# x52, I64# x53, I64# x54, I64# x55, I64# x56, I64# x57, I64# x58, I64# x59, I64# x60, I64# x61, I64# x62, I64# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Int64 where
  broadcast (I64# x) = let !v = broadcastInt64X4# x in MkInt64X64WithVec256 v v v v v v v v v v v v v v v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Int64 where
  selectF (MkBoolX64 !cond) (MkInt64X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) (MkInt64X64WithVec256 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15) = MkInt64X64WithVec256 (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 4) x1 y1) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 8) x2 y2) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 12) x3 y3) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 16) x4 y4) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 20) x5 y5) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 24) x6 y6) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 28) x7 y7) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 32) x8 y8) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 36) x9 y9) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 40) x10 y10) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 44) x11 y11) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 48) x12 y12) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 52) x13 y13) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 56) x14 y14) (selectInt64X4# (fromIntegral $ cond `unsafeShiftR` 60) x15 y15)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany Int64X4# [i0, i1, i2, i3], ShuffleMany Int64X4# [i4, i5, i6, i7], ShuffleMany Int64X4# [i8, i9, i10, i11], ShuffleMany Int64X4# [i12, i13, i14, i15], ShuffleMany Int64X4# [i16, i17, i18, i19], ShuffleMany Int64X4# [i20, i21, i22, i23], ShuffleMany Int64X4# [i24, i25, i26, i27], ShuffleMany Int64X4# [i28, i29, i30, i31], ShuffleMany Int64X4# [i32, i33, i34, i35], ShuffleMany Int64X4# [i36, i37, i38, i39], ShuffleMany Int64X4# [i40, i41, i42, i43], ShuffleMany Int64X4# [i44, i45, i46, i47], ShuffleMany Int64X4# [i48, i49, i50, i51], ShuffleMany Int64X4# [i52, i53, i54, i55], ShuffleMany Int64X4# [i56, i57, i58, i59], ShuffleMany Int64X4# [i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Int64 where
  unaryShuffle (MkInt64X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; _ -> x15 } } in MkInt64X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3] sources) (shuffleMany# @_ @_ @[i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11] sources) (shuffleMany# @_ @_ @[i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19] sources) (shuffleMany# @_ @_ @[i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27] sources) (shuffleMany# @_ @_ @[i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35] sources) (shuffleMany# @_ @_ @[i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43] sources) (shuffleMany# @_ @_ @[i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51] sources) (shuffleMany# @_ @_ @[i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59] sources) (shuffleMany# @_ @_ @[i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany Int64X4# [i0, i1, i2, i3], ShuffleMany Int64X4# [i4, i5, i6, i7], ShuffleMany Int64X4# [i8, i9, i10, i11], ShuffleMany Int64X4# [i12, i13, i14, i15], ShuffleMany Int64X4# [i16, i17, i18, i19], ShuffleMany Int64X4# [i20, i21, i22, i23], ShuffleMany Int64X4# [i24, i25, i26, i27], ShuffleMany Int64X4# [i28, i29, i30, i31], ShuffleMany Int64X4# [i32, i33, i34, i35], ShuffleMany Int64X4# [i36, i37, i38, i39], ShuffleMany Int64X4# [i40, i41, i42, i43], ShuffleMany Int64X4# [i44, i45, i46, i47], ShuffleMany Int64X4# [i48, i49, i50, i51], ShuffleMany Int64X4# [i52, i53, i54, i55], ShuffleMany Int64X4# [i56, i57, i58, i59], ShuffleMany Int64X4# [i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Int64 where
  binaryShuffle (MkInt64X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) (MkInt64X64WithVec256 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; 15 -> x15; 16 -> x16; 17 -> x17; 18 -> x18; 19 -> x19; 20 -> x20; 21 -> x21; 22 -> x22; 23 -> x23; 24 -> x24; 25 -> x25; 26 -> x26; 27 -> x27; 28 -> x28; 29 -> x29; 30 -> x30; _ -> x31 } } in MkInt64X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3] sources) (shuffleMany# @_ @_ @[i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11] sources) (shuffleMany# @_ @_ @[i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19] sources) (shuffleMany# @_ @_ @[i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27] sources) (shuffleMany# @_ @_ @[i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35] sources) (shuffleMany# @_ @_ @[i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43] sources) (shuffleMany# @_ @_ @[i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51] sources) (shuffleMany# @_ @_ @[i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59] sources) (shuffleMany# @_ @_ @[i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Int64 where
  eqF (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (eqInt64X4# u0 v0)) .|. (fromIntegral (eqInt64X4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (eqInt64X4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (eqInt64X4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (eqInt64X4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (eqInt64X4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (eqInt64X4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (eqInt64X4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (eqInt64X4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (eqInt64X4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (eqInt64X4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (eqInt64X4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (eqInt64X4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (eqInt64X4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (eqInt64X4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (eqInt64X4# u15 v15) `unsafeShiftL` 60)
  {-# INLINE eqF #-}
instance OrderedF X64 Int64 where
  ltF (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (ltInt64X4# u0 v0)) .|. (fromIntegral (ltInt64X4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (ltInt64X4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (ltInt64X4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (ltInt64X4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (ltInt64X4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (ltInt64X4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (ltInt64X4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (ltInt64X4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (ltInt64X4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (ltInt64X4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (ltInt64X4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (ltInt64X4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (ltInt64X4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (ltInt64X4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (ltInt64X4# u15 v15) `unsafeShiftL` 60)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Int64) where
  type MinMaxIsCompatibleWithOrd (X64 Int64) = ()
  min (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkInt64X64WithVec256 (minInt64X4# u0 v0) (minInt64X4# u1 v1) (minInt64X4# u2 v2) (minInt64X4# u3 v3) (minInt64X4# u4 v4) (minInt64X4# u5 v5) (minInt64X4# u6 v6) (minInt64X4# u7 v7) (minInt64X4# u8 v8) (minInt64X4# u9 v9) (minInt64X4# u10 v10) (minInt64X4# u11 v11) (minInt64X4# u12 v12) (minInt64X4# u13 v13) (minInt64X4# u14 v14) (minInt64X4# u15 v15)
  max (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkInt64X64WithVec256 (maxInt64X4# u0 v0) (maxInt64X4# u1 v1) (maxInt64X4# u2 v2) (maxInt64X4# u3 v3) (maxInt64X4# u4 v4) (maxInt64X4# u5 v5) (maxInt64X4# u6 v6) (maxInt64X4# u7 v7) (maxInt64X4# u8 v8) (maxInt64X4# u9 v9) (maxInt64X4# u10 v10) (maxInt64X4# u11 v11) (maxInt64X4# u12 v12) (maxInt64X4# u13 v13) (maxInt64X4# u14 v14) (maxInt64X4# u15 v15)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X64 Int64 where
  plusF (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkInt64X64WithVec256 (plusInt64X4# u0 v0) (plusInt64X4# u1 v1) (plusInt64X4# u2 v2) (plusInt64X4# u3 v3) (plusInt64X4# u4 v4) (plusInt64X4# u5 v5) (plusInt64X4# u6 v6) (plusInt64X4# u7 v7) (plusInt64X4# u8 v8) (plusInt64X4# u9 v9) (plusInt64X4# u10 v10) (plusInt64X4# u11 v11) (plusInt64X4# u12 v12) (plusInt64X4# u13 v13) (plusInt64X4# u14 v14) (plusInt64X4# u15 v15)
  minusF (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkInt64X64WithVec256 (minusInt64X4# u0 v0) (minusInt64X4# u1 v1) (minusInt64X4# u2 v2) (minusInt64X4# u3 v3) (minusInt64X4# u4 v4) (minusInt64X4# u5 v5) (minusInt64X4# u6 v6) (minusInt64X4# u7 v7) (minusInt64X4# u8 v8) (minusInt64X4# u9 v9) (minusInt64X4# u10 v10) (minusInt64X4# u11 v11) (minusInt64X4# u12 v12) (minusInt64X4# u13 v13) (minusInt64X4# u14 v14) (minusInt64X4# u15 v15)
  timesF (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkInt64X64WithVec256 (timesInt64X4# u0 v0) (timesInt64X4# u1 v1) (timesInt64X4# u2 v2) (timesInt64X4# u3 v3) (timesInt64X4# u4 v4) (timesInt64X4# u5 v5) (timesInt64X4# u6 v6) (timesInt64X4# u7 v7) (timesInt64X4# u8 v8) (timesInt64X4# u9 v9) (timesInt64X4# u10 v10) (timesInt64X4# u11 v11) (timesInt64X4# u12 v12) (timesInt64X4# u13 v13) (timesInt64X4# u14 v14) (timesInt64X4# u15 v15)
  negateF (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) = MkInt64X64WithVec256 (negateInt64X4# u0) (negateInt64X4# u1) (negateInt64X4# u2) (negateInt64X4# u3) (negateInt64X4# u4) (negateInt64X4# u5) (negateInt64X4# u6) (negateInt64X4# u7) (negateInt64X4# u8) (negateInt64X4# u9) (negateInt64X4# u10) (negateInt64X4# u11) (negateInt64X4# u12) (negateInt64X4# u13) (negateInt64X4# u14) (negateInt64X4# u15)
  absF (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) = MkInt64X64WithVec256 (absInt64X4# u0) (absInt64X4# u1) (absInt64X4# u2) (absInt64X4# u3) (absInt64X4# u4) (absInt64X4# u5) (absInt64X4# u6) (absInt64X4# u7) (absInt64X4# u8) (absInt64X4# u9) (absInt64X4# u10) (absInt64X4# u11) (absInt64X4# u12) (absInt64X4# u13) (absInt64X4# u14) (absInt64X4# u15)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
  {-# INLINE absF #-}
instance Boolean (X64 Int64) where
  (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) .&. (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkInt64X64WithVec256 (andInt64X4# u0 v0) (andInt64X4# u1 v1) (andInt64X4# u2 v2) (andInt64X4# u3 v3) (andInt64X4# u4 v4) (andInt64X4# u5 v5) (andInt64X4# u6 v6) (andInt64X4# u7 v7) (andInt64X4# u8 v8) (andInt64X4# u9 v9) (andInt64X4# u10 v10) (andInt64X4# u11 v11) (andInt64X4# u12 v12) (andInt64X4# u13 v13) (andInt64X4# u14 v14) (andInt64X4# u15 v15)
  (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) .|. (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkInt64X64WithVec256 (orInt64X4# u0 v0) (orInt64X4# u1 v1) (orInt64X4# u2 v2) (orInt64X4# u3 v3) (orInt64X4# u4 v4) (orInt64X4# u5 v5) (orInt64X4# u6 v6) (orInt64X4# u7 v7) (orInt64X4# u8 v8) (orInt64X4# u9 v9) (orInt64X4# u10 v10) (orInt64X4# u11 v11) (orInt64X4# u12 v12) (orInt64X4# u13 v13) (orInt64X4# u14 v14) (orInt64X4# u15 v15)
  xor (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkInt64X64WithVec256 (xorInt64X4# u0 v0) (xorInt64X4# u1 v1) (xorInt64X4# u2 v2) (xorInt64X4# u3 v3) (xorInt64X4# u4 v4) (xorInt64X4# u5 v5) (xorInt64X4# u6 v6) (xorInt64X4# u7 v7) (xorInt64X4# u8 v8) (xorInt64X4# u9 v9) (xorInt64X4# u10 v10) (xorInt64X4# u11 v11) (xorInt64X4# u12 v12) (xorInt64X4# u13 v13) (xorInt64X4# u14 v14) (xorInt64X4# u15 v15)
  complement (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) = MkInt64X64WithVec256 (complementInt64X4# u0) (complementInt64X4# u1) (complementInt64X4# u2) (complementInt64X4# u3) (complementInt64X4# u4) (complementInt64X4# u5) (complementInt64X4# u6) (complementInt64X4# u7) (complementInt64X4# u8) (complementInt64X4# u9) (complementInt64X4# u10) (complementInt64X4# u11) (complementInt64X4# u12) (complementInt64X4# u13) (complementInt64X4# u14) (complementInt64X4# u15)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X64 Int64) where
  shiftL (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (I# i) = MkInt64X64WithVec256 (shiftLInt64X4# u0 i) (shiftLInt64X4# u1 i) (shiftLInt64X4# u2 i) (shiftLInt64X4# u3 i) (shiftLInt64X4# u4 i) (shiftLInt64X4# u5 i) (shiftLInt64X4# u6 i) (shiftLInt64X4# u7 i) (shiftLInt64X4# u8 i) (shiftLInt64X4# u9 i) (shiftLInt64X4# u10 i) (shiftLInt64X4# u11 i) (shiftLInt64X4# u12 i) (shiftLInt64X4# u13 i) (shiftLInt64X4# u14 i) (shiftLInt64X4# u15 i)
  shiftR (MkInt64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (I# i) = MkInt64X64WithVec256 (shiftRInt64X4# u0 i) (shiftRInt64X4# u1 i) (shiftRInt64X4# u2 i) (shiftRInt64X4# u3 i) (shiftRInt64X4# u4 i) (shiftRInt64X4# u5 i) (shiftRInt64X4# u6 i) (shiftRInt64X4# u7 i) (shiftRInt64X4# u8 i) (shiftRInt64X4# u9 i) (shiftRInt64X4# u10 i) (shiftRInt64X4# u11 i) (shiftRInt64X4# u12 i) (shiftRInt64X4# u13 i) (shiftRInt64X4# u14 i) (shiftRInt64X4# u15 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X64 Int64 where
  enumFromZero = MkInt64X64WithVec256 (packInt64X4# (# 0#Int64, 1#Int64, 2#Int64, 3#Int64 #)) (packInt64X4# (# 4#Int64, 5#Int64, 6#Int64, 7#Int64 #)) (packInt64X4# (# 8#Int64, 9#Int64, 10#Int64, 11#Int64 #)) (packInt64X4# (# 12#Int64, 13#Int64, 14#Int64, 15#Int64 #)) (packInt64X4# (# 16#Int64, 17#Int64, 18#Int64, 19#Int64 #)) (packInt64X4# (# 20#Int64, 21#Int64, 22#Int64, 23#Int64 #)) (packInt64X4# (# 24#Int64, 25#Int64, 26#Int64, 27#Int64 #)) (packInt64X4# (# 28#Int64, 29#Int64, 30#Int64, 31#Int64 #)) (packInt64X4# (# 32#Int64, 33#Int64, 34#Int64, 35#Int64 #)) (packInt64X4# (# 36#Int64, 37#Int64, 38#Int64, 39#Int64 #)) (packInt64X4# (# 40#Int64, 41#Int64, 42#Int64, 43#Int64 #)) (packInt64X4# (# 44#Int64, 45#Int64, 46#Int64, 47#Int64 #)) (packInt64X4# (# 48#Int64, 49#Int64, 50#Int64, 51#Int64 #)) (packInt64X4# (# 52#Int64, 53#Int64, 54#Int64, 55#Int64 #)) (packInt64X4# (# 56#Int64, 57#Int64, 58#Int64, 59#Int64 #)) (packInt64X4# (# 60#Int64, 61#Int64, 62#Int64, 63#Int64 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Int64 where
  indexByteArraySIMD# ba i = MkInt64X64WithVec256 (indexInt64ArrayAsInt64X4# ba i) (indexInt64ArrayAsInt64X4# ba (i +# 4#)) (indexInt64ArrayAsInt64X4# ba (i +# 8#)) (indexInt64ArrayAsInt64X4# ba (i +# 12#)) (indexInt64ArrayAsInt64X4# ba (i +# 16#)) (indexInt64ArrayAsInt64X4# ba (i +# 20#)) (indexInt64ArrayAsInt64X4# ba (i +# 24#)) (indexInt64ArrayAsInt64X4# ba (i +# 28#)) (indexInt64ArrayAsInt64X4# ba (i +# 32#)) (indexInt64ArrayAsInt64X4# ba (i +# 36#)) (indexInt64ArrayAsInt64X4# ba (i +# 40#)) (indexInt64ArrayAsInt64X4# ba (i +# 44#)) (indexInt64ArrayAsInt64X4# ba (i +# 48#)) (indexInt64ArrayAsInt64X4# ba (i +# 52#)) (indexInt64ArrayAsInt64X4# ba (i +# 56#)) (indexInt64ArrayAsInt64X4# ba (i +# 60#))
  readByteArraySIMD# mba i s0 = case readInt64ArrayAsInt64X4# mba i s0 of (# s1, v0 #) -> case readInt64ArrayAsInt64X4# mba (i +# 4#) s1 of (# s2, v1 #) -> case readInt64ArrayAsInt64X4# mba (i +# 8#) s2 of (# s3, v2 #) -> case readInt64ArrayAsInt64X4# mba (i +# 12#) s3 of (# s4, v3 #) -> case readInt64ArrayAsInt64X4# mba (i +# 16#) s4 of (# s5, v4 #) -> case readInt64ArrayAsInt64X4# mba (i +# 20#) s5 of (# s6, v5 #) -> case readInt64ArrayAsInt64X4# mba (i +# 24#) s6 of (# s7, v6 #) -> case readInt64ArrayAsInt64X4# mba (i +# 28#) s7 of (# s8, v7 #) -> case readInt64ArrayAsInt64X4# mba (i +# 32#) s8 of (# s9, v8 #) -> case readInt64ArrayAsInt64X4# mba (i +# 36#) s9 of (# s10, v9 #) -> case readInt64ArrayAsInt64X4# mba (i +# 40#) s10 of (# s11, v10 #) -> case readInt64ArrayAsInt64X4# mba (i +# 44#) s11 of (# s12, v11 #) -> case readInt64ArrayAsInt64X4# mba (i +# 48#) s12 of (# s13, v12 #) -> case readInt64ArrayAsInt64X4# mba (i +# 52#) s13 of (# s14, v13 #) -> case readInt64ArrayAsInt64X4# mba (i +# 56#) s14 of (# s15, v14 #) -> case readInt64ArrayAsInt64X4# mba (i +# 60#) s15 of (# s16, v15 #) -> (# s16, MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 #)
  writeByteArraySIMD# mba i (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) s0 = case writeInt64ArrayAsInt64X4# mba i v0 s0 of s1 -> case writeInt64ArrayAsInt64X4# mba (i +# 4#) v1 s1 of s2 -> case writeInt64ArrayAsInt64X4# mba (i +# 8#) v2 s2 of s3 -> case writeInt64ArrayAsInt64X4# mba (i +# 12#) v3 s3 of s4 -> case writeInt64ArrayAsInt64X4# mba (i +# 16#) v4 s4 of s5 -> case writeInt64ArrayAsInt64X4# mba (i +# 20#) v5 s5 of s6 -> case writeInt64ArrayAsInt64X4# mba (i +# 24#) v6 s6 of s7 -> case writeInt64ArrayAsInt64X4# mba (i +# 28#) v7 s7 of s8 -> case writeInt64ArrayAsInt64X4# mba (i +# 32#) v8 s8 of s9 -> case writeInt64ArrayAsInt64X4# mba (i +# 36#) v9 s9 of s10 -> case writeInt64ArrayAsInt64X4# mba (i +# 40#) v10 s10 of s11 -> case writeInt64ArrayAsInt64X4# mba (i +# 44#) v11 s11 of s12 -> case writeInt64ArrayAsInt64X4# mba (i +# 48#) v12 s12 of s13 -> case writeInt64ArrayAsInt64X4# mba (i +# 52#) v13 s13 of s14 -> case writeInt64ArrayAsInt64X4# mba (i +# 56#) v14 s14 of s15 -> writeInt64ArrayAsInt64X4# mba (i +# 60#) v15 s15
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Int64 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readInt64OffAddrAsInt64X4# addr i s0 of (# s1, v0 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 4#) s1 of (# s2, v1 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 8#) s2 of (# s3, v2 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 12#) s3 of (# s4, v3 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 16#) s4 of (# s5, v4 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 20#) s5 of (# s6, v5 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 24#) s6 of (# s7, v6 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 28#) s7 of (# s8, v7 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 32#) s8 of (# s9, v8 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 36#) s9 of (# s10, v9 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 40#) s10 of (# s11, v10 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 44#) s11 of (# s12, v11 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 48#) s12 of (# s13, v12 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 52#) s13 of (# s14, v13 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 56#) s14 of (# s15, v14 #) -> case readInt64OffAddrAsInt64X4# addr (i +# 60#) s15 of (# s16, v15 #) -> (# s16, MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = IO (\s0 -> case writeInt64OffAddrAsInt64X4# addr i v0 s0 of s1 -> case writeInt64OffAddrAsInt64X4# addr (i +# 4#) v1 s1 of s2 -> case writeInt64OffAddrAsInt64X4# addr (i +# 8#) v2 s2 of s3 -> case writeInt64OffAddrAsInt64X4# addr (i +# 12#) v3 s3 of s4 -> case writeInt64OffAddrAsInt64X4# addr (i +# 16#) v4 s4 of s5 -> case writeInt64OffAddrAsInt64X4# addr (i +# 20#) v5 s5 of s6 -> case writeInt64OffAddrAsInt64X4# addr (i +# 24#) v6 s6 of s7 -> case writeInt64OffAddrAsInt64X4# addr (i +# 28#) v7 s7 of s8 -> case writeInt64OffAddrAsInt64X4# addr (i +# 32#) v8 s8 of s9 -> case writeInt64OffAddrAsInt64X4# addr (i +# 36#) v9 s9 of s10 -> case writeInt64OffAddrAsInt64X4# addr (i +# 40#) v10 s10 of s11 -> case writeInt64OffAddrAsInt64X4# addr (i +# 44#) v11 s11 of s12 -> case writeInt64OffAddrAsInt64X4# addr (i +# 48#) v12 s12 of s13 -> case writeInt64OffAddrAsInt64X4# addr (i +# 52#) v13 s13 of s14 -> case writeInt64OffAddrAsInt64X4# addr (i +# 56#) v14 s14 of s15 -> case writeInt64OffAddrAsInt64X4# addr (i +# 60#) v15 s15 of s16 -> (# s16, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X64 Word8 = MkWord8X64WithVec256 Word8X32# Word8X32#
instance PackX64 X64 Word8 where
  mkX64 (W8# x0) (W8# x1) (W8# x2) (W8# x3) (W8# x4) (W8# x5) (W8# x6) (W8# x7) (W8# x8) (W8# x9) (W8# x10) (W8# x11) (W8# x12) (W8# x13) (W8# x14) (W8# x15) (W8# x16) (W8# x17) (W8# x18) (W8# x19) (W8# x20) (W8# x21) (W8# x22) (W8# x23) (W8# x24) (W8# x25) (W8# x26) (W8# x27) (W8# x28) (W8# x29) (W8# x30) (W8# x31) (W8# x32) (W8# x33) (W8# x34) (W8# x35) (W8# x36) (W8# x37) (W8# x38) (W8# x39) (W8# x40) (W8# x41) (W8# x42) (W8# x43) (W8# x44) (W8# x45) (W8# x46) (W8# x47) (W8# x48) (W8# x49) (W8# x50) (W8# x51) (W8# x52) (W8# x53) (W8# x54) (W8# x55) (W8# x56) (W8# x57) (W8# x58) (W8# x59) (W8# x60) (W8# x61) (W8# x62) (W8# x63) = MkWord8X64WithVec256 (packWord8X32# (# x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31 #)) (packWord8X32# (# x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47, x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63 #))
  unpackX64 (MkWord8X64WithVec256 v0 v1) = case unpackWord8X32# v0 of (# x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31 #) -> case unpackWord8X32# v1 of (# x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47, x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63 #) -> (W8# x0, W8# x1, W8# x2, W8# x3, W8# x4, W8# x5, W8# x6, W8# x7, W8# x8, W8# x9, W8# x10, W8# x11, W8# x12, W8# x13, W8# x14, W8# x15, W8# x16, W8# x17, W8# x18, W8# x19, W8# x20, W8# x21, W8# x22, W8# x23, W8# x24, W8# x25, W8# x26, W8# x27, W8# x28, W8# x29, W8# x30, W8# x31, W8# x32, W8# x33, W8# x34, W8# x35, W8# x36, W8# x37, W8# x38, W8# x39, W8# x40, W8# x41, W8# x42, W8# x43, W8# x44, W8# x45, W8# x46, W8# x47, W8# x48, W8# x49, W8# x50, W8# x51, W8# x52, W8# x53, W8# x54, W8# x55, W8# x56, W8# x57, W8# x58, W8# x59, W8# x60, W8# x61, W8# x62, W8# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Word8 where
  broadcast (W8# x) = let !v = broadcastWord8X32# x in MkWord8X64WithVec256 v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Word8 where
  selectF (MkBoolX64 !cond) (MkWord8X64WithVec256 x0 x1) (MkWord8X64WithVec256 y0 y1) = MkWord8X64WithVec256 (selectWord8X32# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectWord8X32# (fromIntegral $ cond `unsafeShiftR` 32) x1 y1)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany Word8X32# [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Word8X32# [i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Word8 where
  unaryShuffle (MkWord8X64WithVec256 x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkWord8X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany Word8X32# [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Word8X32# [i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Word8 where
  binaryShuffle (MkWord8X64WithVec256 x0 x1) (MkWord8X64WithVec256 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord8X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Word8 where
  eqF (MkWord8X64WithVec256 u0 u1) (MkWord8X64WithVec256 v0 v1) = MkBoolX64 $ (fromIntegral (eqWord8X32# u0 v0)) .|. (fromIntegral (eqWord8X32# u1 v1) `unsafeShiftL` 32)
  {-# INLINE eqF #-}
instance OrderedF X64 Word8 where
  ltF (MkWord8X64WithVec256 u0 u1) (MkWord8X64WithVec256 v0 v1) = MkBoolX64 $ (fromIntegral (ltWord8X32# u0 v0)) .|. (fromIntegral (ltWord8X32# u1 v1) `unsafeShiftL` 32)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Word8) where
  type MinMaxIsCompatibleWithOrd (X64 Word8) = ()
  min (MkWord8X64WithVec256 u0 u1) (MkWord8X64WithVec256 v0 v1) = MkWord8X64WithVec256 (minWord8X32# u0 v0) (minWord8X32# u1 v1)
  max (MkWord8X64WithVec256 u0 u1) (MkWord8X64WithVec256 v0 v1) = MkWord8X64WithVec256 (maxWord8X32# u0 v0) (maxWord8X32# u1 v1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X64 Word8 where
  plusF (MkWord8X64WithVec256 u0 u1) (MkWord8X64WithVec256 v0 v1) = MkWord8X64WithVec256 (plusWord8X32# u0 v0) (plusWord8X32# u1 v1)
  minusF (MkWord8X64WithVec256 u0 u1) (MkWord8X64WithVec256 v0 v1) = MkWord8X64WithVec256 (minusWord8X32# u0 v0) (minusWord8X32# u1 v1)
  timesF (MkWord8X64WithVec256 u0 u1) (MkWord8X64WithVec256 v0 v1) = MkWord8X64WithVec256 (timesWord8X32# u0 v0) (timesWord8X32# u1 v1)
  -- Currently, there is no negateWord8X32#
  absF x = x
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE absF #-}
instance Boolean (X64 Word8) where
  (MkWord8X64WithVec256 u0 u1) .&. (MkWord8X64WithVec256 v0 v1) = MkWord8X64WithVec256 (andWord8X32# u0 v0) (andWord8X32# u1 v1)
  (MkWord8X64WithVec256 u0 u1) .|. (MkWord8X64WithVec256 v0 v1) = MkWord8X64WithVec256 (orWord8X32# u0 v0) (orWord8X32# u1 v1)
  xor (MkWord8X64WithVec256 u0 u1) (MkWord8X64WithVec256 v0 v1) = MkWord8X64WithVec256 (xorWord8X32# u0 v0) (xorWord8X32# u1 v1)
  complement (MkWord8X64WithVec256 u0 u1) = MkWord8X64WithVec256 (complementWord8X32# u0) (complementWord8X32# u1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X64 Word8) where
  shiftL (MkWord8X64WithVec256 u0 u1) (I# i) = MkWord8X64WithVec256 (shiftLWord8X32# u0 i) (shiftLWord8X32# u1 i)
  shiftR (MkWord8X64WithVec256 u0 u1) (I# i) = MkWord8X64WithVec256 (shiftRWord8X32# u0 i) (shiftRWord8X32# u1 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X64 Word8 where
  enumFromZero = MkWord8X64WithVec256 (packWord8X32# (# 0#Word8, 1#Word8, 2#Word8, 3#Word8, 4#Word8, 5#Word8, 6#Word8, 7#Word8, 8#Word8, 9#Word8, 10#Word8, 11#Word8, 12#Word8, 13#Word8, 14#Word8, 15#Word8, 16#Word8, 17#Word8, 18#Word8, 19#Word8, 20#Word8, 21#Word8, 22#Word8, 23#Word8, 24#Word8, 25#Word8, 26#Word8, 27#Word8, 28#Word8, 29#Word8, 30#Word8, 31#Word8 #)) (packWord8X32# (# 32#Word8, 33#Word8, 34#Word8, 35#Word8, 36#Word8, 37#Word8, 38#Word8, 39#Word8, 40#Word8, 41#Word8, 42#Word8, 43#Word8, 44#Word8, 45#Word8, 46#Word8, 47#Word8, 48#Word8, 49#Word8, 50#Word8, 51#Word8, 52#Word8, 53#Word8, 54#Word8, 55#Word8, 56#Word8, 57#Word8, 58#Word8, 59#Word8, 60#Word8, 61#Word8, 62#Word8, 63#Word8 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Word8 where
  indexByteArraySIMD# ba i = MkWord8X64WithVec256 (indexWord8ArrayAsWord8X32# ba i) (indexWord8ArrayAsWord8X32# ba (i +# 32#))
  readByteArraySIMD# mba i s0 = case readWord8ArrayAsWord8X32# mba i s0 of (# s1, v0 #) -> case readWord8ArrayAsWord8X32# mba (i +# 32#) s1 of (# s2, v1 #) -> (# s2, MkWord8X64WithVec256 v0 v1 #)
  writeByteArraySIMD# mba i (MkWord8X64WithVec256 v0 v1) s0 = case writeWord8ArrayAsWord8X32# mba i v0 s0 of s1 -> writeWord8ArrayAsWord8X32# mba (i +# 32#) v1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Word8 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readWord8OffAddrAsWord8X32# addr i s0 of (# s1, v0 #) -> case readWord8OffAddrAsWord8X32# addr (i +# 32#) s1 of (# s2, v1 #) -> (# s2, MkWord8X64WithVec256 v0 v1 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord8X64WithVec256 v0 v1) = IO (\s0 -> case writeWord8OffAddrAsWord8X32# addr i v0 s0 of s1 -> case writeWord8OffAddrAsWord8X32# addr (i +# 32#) v1 s1 of s2 -> (# s2, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X64 Word16 = MkWord16X64WithVec256 Word16X16# Word16X16# Word16X16# Word16X16#
instance PackX64 X64 Word16 where
  mkX64 (W16# x0) (W16# x1) (W16# x2) (W16# x3) (W16# x4) (W16# x5) (W16# x6) (W16# x7) (W16# x8) (W16# x9) (W16# x10) (W16# x11) (W16# x12) (W16# x13) (W16# x14) (W16# x15) (W16# x16) (W16# x17) (W16# x18) (W16# x19) (W16# x20) (W16# x21) (W16# x22) (W16# x23) (W16# x24) (W16# x25) (W16# x26) (W16# x27) (W16# x28) (W16# x29) (W16# x30) (W16# x31) (W16# x32) (W16# x33) (W16# x34) (W16# x35) (W16# x36) (W16# x37) (W16# x38) (W16# x39) (W16# x40) (W16# x41) (W16# x42) (W16# x43) (W16# x44) (W16# x45) (W16# x46) (W16# x47) (W16# x48) (W16# x49) (W16# x50) (W16# x51) (W16# x52) (W16# x53) (W16# x54) (W16# x55) (W16# x56) (W16# x57) (W16# x58) (W16# x59) (W16# x60) (W16# x61) (W16# x62) (W16# x63) = MkWord16X64WithVec256 (packWord16X16# (# x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15 #)) (packWord16X16# (# x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31 #)) (packWord16X16# (# x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47 #)) (packWord16X16# (# x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63 #))
  unpackX64 (MkWord16X64WithVec256 v0 v1 v2 v3) = case unpackWord16X16# v0 of (# x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15 #) -> case unpackWord16X16# v1 of (# x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31 #) -> case unpackWord16X16# v2 of (# x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47 #) -> case unpackWord16X16# v3 of (# x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63 #) -> (W16# x0, W16# x1, W16# x2, W16# x3, W16# x4, W16# x5, W16# x6, W16# x7, W16# x8, W16# x9, W16# x10, W16# x11, W16# x12, W16# x13, W16# x14, W16# x15, W16# x16, W16# x17, W16# x18, W16# x19, W16# x20, W16# x21, W16# x22, W16# x23, W16# x24, W16# x25, W16# x26, W16# x27, W16# x28, W16# x29, W16# x30, W16# x31, W16# x32, W16# x33, W16# x34, W16# x35, W16# x36, W16# x37, W16# x38, W16# x39, W16# x40, W16# x41, W16# x42, W16# x43, W16# x44, W16# x45, W16# x46, W16# x47, W16# x48, W16# x49, W16# x50, W16# x51, W16# x52, W16# x53, W16# x54, W16# x55, W16# x56, W16# x57, W16# x58, W16# x59, W16# x60, W16# x61, W16# x62, W16# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Word16 where
  broadcast (W16# x) = let !v = broadcastWord16X16# x in MkWord16X64WithVec256 v v v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Word16 where
  selectF (MkBoolX64 !cond) (MkWord16X64WithVec256 x0 x1 x2 x3) (MkWord16X64WithVec256 y0 y1 y2 y3) = MkWord16X64WithVec256 (selectWord16X16# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectWord16X16# (fromIntegral $ cond `unsafeShiftR` 16) x1 y1) (selectWord16X16# (fromIntegral $ cond `unsafeShiftR` 32) x2 y2) (selectWord16X16# (fromIntegral $ cond `unsafeShiftR` 48) x3 y3)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany Word16X16# [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany Word16X16# [i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Word16X16# [i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany Word16X16# [i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Word16 where
  unaryShuffle (MkWord16X64WithVec256 x0 x1 x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord16X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany Word16X16# [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany Word16X16# [i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Word16X16# [i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany Word16X16# [i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Word16 where
  binaryShuffle (MkWord16X64WithVec256 x0 x1 x2 x3) (MkWord16X64WithVec256 x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkWord16X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Word16 where
  eqF (MkWord16X64WithVec256 u0 u1 u2 u3) (MkWord16X64WithVec256 v0 v1 v2 v3) = MkBoolX64 $ (fromIntegral (eqWord16X16# u0 v0)) .|. (fromIntegral (eqWord16X16# u1 v1) `unsafeShiftL` 16) .|. (fromIntegral (eqWord16X16# u2 v2) `unsafeShiftL` 32) .|. (fromIntegral (eqWord16X16# u3 v3) `unsafeShiftL` 48)
  {-# INLINE eqF #-}
instance OrderedF X64 Word16 where
  ltF (MkWord16X64WithVec256 u0 u1 u2 u3) (MkWord16X64WithVec256 v0 v1 v2 v3) = MkBoolX64 $ (fromIntegral (ltWord16X16# u0 v0)) .|. (fromIntegral (ltWord16X16# u1 v1) `unsafeShiftL` 16) .|. (fromIntegral (ltWord16X16# u2 v2) `unsafeShiftL` 32) .|. (fromIntegral (ltWord16X16# u3 v3) `unsafeShiftL` 48)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Word16) where
  type MinMaxIsCompatibleWithOrd (X64 Word16) = ()
  min (MkWord16X64WithVec256 u0 u1 u2 u3) (MkWord16X64WithVec256 v0 v1 v2 v3) = MkWord16X64WithVec256 (minWord16X16# u0 v0) (minWord16X16# u1 v1) (minWord16X16# u2 v2) (minWord16X16# u3 v3)
  max (MkWord16X64WithVec256 u0 u1 u2 u3) (MkWord16X64WithVec256 v0 v1 v2 v3) = MkWord16X64WithVec256 (maxWord16X16# u0 v0) (maxWord16X16# u1 v1) (maxWord16X16# u2 v2) (maxWord16X16# u3 v3)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X64 Word16 where
  plusF (MkWord16X64WithVec256 u0 u1 u2 u3) (MkWord16X64WithVec256 v0 v1 v2 v3) = MkWord16X64WithVec256 (plusWord16X16# u0 v0) (plusWord16X16# u1 v1) (plusWord16X16# u2 v2) (plusWord16X16# u3 v3)
  minusF (MkWord16X64WithVec256 u0 u1 u2 u3) (MkWord16X64WithVec256 v0 v1 v2 v3) = MkWord16X64WithVec256 (minusWord16X16# u0 v0) (minusWord16X16# u1 v1) (minusWord16X16# u2 v2) (minusWord16X16# u3 v3)
  timesF (MkWord16X64WithVec256 u0 u1 u2 u3) (MkWord16X64WithVec256 v0 v1 v2 v3) = MkWord16X64WithVec256 (timesWord16X16# u0 v0) (timesWord16X16# u1 v1) (timesWord16X16# u2 v2) (timesWord16X16# u3 v3)
  -- Currently, there is no negateWord16X16#
  absF x = x
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE absF #-}
instance Boolean (X64 Word16) where
  (MkWord16X64WithVec256 u0 u1 u2 u3) .&. (MkWord16X64WithVec256 v0 v1 v2 v3) = MkWord16X64WithVec256 (andWord16X16# u0 v0) (andWord16X16# u1 v1) (andWord16X16# u2 v2) (andWord16X16# u3 v3)
  (MkWord16X64WithVec256 u0 u1 u2 u3) .|. (MkWord16X64WithVec256 v0 v1 v2 v3) = MkWord16X64WithVec256 (orWord16X16# u0 v0) (orWord16X16# u1 v1) (orWord16X16# u2 v2) (orWord16X16# u3 v3)
  xor (MkWord16X64WithVec256 u0 u1 u2 u3) (MkWord16X64WithVec256 v0 v1 v2 v3) = MkWord16X64WithVec256 (xorWord16X16# u0 v0) (xorWord16X16# u1 v1) (xorWord16X16# u2 v2) (xorWord16X16# u3 v3)
  complement (MkWord16X64WithVec256 u0 u1 u2 u3) = MkWord16X64WithVec256 (complementWord16X16# u0) (complementWord16X16# u1) (complementWord16X16# u2) (complementWord16X16# u3)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X64 Word16) where
  shiftL (MkWord16X64WithVec256 u0 u1 u2 u3) (I# i) = MkWord16X64WithVec256 (shiftLWord16X16# u0 i) (shiftLWord16X16# u1 i) (shiftLWord16X16# u2 i) (shiftLWord16X16# u3 i)
  shiftR (MkWord16X64WithVec256 u0 u1 u2 u3) (I# i) = MkWord16X64WithVec256 (shiftRWord16X16# u0 i) (shiftRWord16X16# u1 i) (shiftRWord16X16# u2 i) (shiftRWord16X16# u3 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X64 Word16 where
  enumFromZero = MkWord16X64WithVec256 (packWord16X16# (# 0#Word16, 1#Word16, 2#Word16, 3#Word16, 4#Word16, 5#Word16, 6#Word16, 7#Word16, 8#Word16, 9#Word16, 10#Word16, 11#Word16, 12#Word16, 13#Word16, 14#Word16, 15#Word16 #)) (packWord16X16# (# 16#Word16, 17#Word16, 18#Word16, 19#Word16, 20#Word16, 21#Word16, 22#Word16, 23#Word16, 24#Word16, 25#Word16, 26#Word16, 27#Word16, 28#Word16, 29#Word16, 30#Word16, 31#Word16 #)) (packWord16X16# (# 32#Word16, 33#Word16, 34#Word16, 35#Word16, 36#Word16, 37#Word16, 38#Word16, 39#Word16, 40#Word16, 41#Word16, 42#Word16, 43#Word16, 44#Word16, 45#Word16, 46#Word16, 47#Word16 #)) (packWord16X16# (# 48#Word16, 49#Word16, 50#Word16, 51#Word16, 52#Word16, 53#Word16, 54#Word16, 55#Word16, 56#Word16, 57#Word16, 58#Word16, 59#Word16, 60#Word16, 61#Word16, 62#Word16, 63#Word16 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Word16 where
  indexByteArraySIMD# ba i = MkWord16X64WithVec256 (indexWord16ArrayAsWord16X16# ba i) (indexWord16ArrayAsWord16X16# ba (i +# 16#)) (indexWord16ArrayAsWord16X16# ba (i +# 32#)) (indexWord16ArrayAsWord16X16# ba (i +# 48#))
  readByteArraySIMD# mba i s0 = case readWord16ArrayAsWord16X16# mba i s0 of (# s1, v0 #) -> case readWord16ArrayAsWord16X16# mba (i +# 16#) s1 of (# s2, v1 #) -> case readWord16ArrayAsWord16X16# mba (i +# 32#) s2 of (# s3, v2 #) -> case readWord16ArrayAsWord16X16# mba (i +# 48#) s3 of (# s4, v3 #) -> (# s4, MkWord16X64WithVec256 v0 v1 v2 v3 #)
  writeByteArraySIMD# mba i (MkWord16X64WithVec256 v0 v1 v2 v3) s0 = case writeWord16ArrayAsWord16X16# mba i v0 s0 of s1 -> case writeWord16ArrayAsWord16X16# mba (i +# 16#) v1 s1 of s2 -> case writeWord16ArrayAsWord16X16# mba (i +# 32#) v2 s2 of s3 -> writeWord16ArrayAsWord16X16# mba (i +# 48#) v3 s3
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Word16 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readWord16OffAddrAsWord16X16# addr i s0 of (# s1, v0 #) -> case readWord16OffAddrAsWord16X16# addr (i +# 16#) s1 of (# s2, v1 #) -> case readWord16OffAddrAsWord16X16# addr (i +# 32#) s2 of (# s3, v2 #) -> case readWord16OffAddrAsWord16X16# addr (i +# 48#) s3 of (# s4, v3 #) -> (# s4, MkWord16X64WithVec256 v0 v1 v2 v3 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord16X64WithVec256 v0 v1 v2 v3) = IO (\s0 -> case writeWord16OffAddrAsWord16X16# addr i v0 s0 of s1 -> case writeWord16OffAddrAsWord16X16# addr (i +# 16#) v1 s1 of s2 -> case writeWord16OffAddrAsWord16X16# addr (i +# 32#) v2 s2 of s3 -> case writeWord16OffAddrAsWord16X16# addr (i +# 48#) v3 s3 of s4 -> (# s4, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X64 Word32 = MkWord32X64WithVec256 Word32X8# Word32X8# Word32X8# Word32X8# Word32X8# Word32X8# Word32X8# Word32X8#
instance PackX64 X64 Word32 where
  mkX64 (W32# x0) (W32# x1) (W32# x2) (W32# x3) (W32# x4) (W32# x5) (W32# x6) (W32# x7) (W32# x8) (W32# x9) (W32# x10) (W32# x11) (W32# x12) (W32# x13) (W32# x14) (W32# x15) (W32# x16) (W32# x17) (W32# x18) (W32# x19) (W32# x20) (W32# x21) (W32# x22) (W32# x23) (W32# x24) (W32# x25) (W32# x26) (W32# x27) (W32# x28) (W32# x29) (W32# x30) (W32# x31) (W32# x32) (W32# x33) (W32# x34) (W32# x35) (W32# x36) (W32# x37) (W32# x38) (W32# x39) (W32# x40) (W32# x41) (W32# x42) (W32# x43) (W32# x44) (W32# x45) (W32# x46) (W32# x47) (W32# x48) (W32# x49) (W32# x50) (W32# x51) (W32# x52) (W32# x53) (W32# x54) (W32# x55) (W32# x56) (W32# x57) (W32# x58) (W32# x59) (W32# x60) (W32# x61) (W32# x62) (W32# x63) = MkWord32X64WithVec256 (packWord32X8# (# x0, x1, x2, x3, x4, x5, x6, x7 #)) (packWord32X8# (# x8, x9, x10, x11, x12, x13, x14, x15 #)) (packWord32X8# (# x16, x17, x18, x19, x20, x21, x22, x23 #)) (packWord32X8# (# x24, x25, x26, x27, x28, x29, x30, x31 #)) (packWord32X8# (# x32, x33, x34, x35, x36, x37, x38, x39 #)) (packWord32X8# (# x40, x41, x42, x43, x44, x45, x46, x47 #)) (packWord32X8# (# x48, x49, x50, x51, x52, x53, x54, x55 #)) (packWord32X8# (# x56, x57, x58, x59, x60, x61, x62, x63 #))
  unpackX64 (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = case unpackWord32X8# v0 of (# x0, x1, x2, x3, x4, x5, x6, x7 #) -> case unpackWord32X8# v1 of (# x8, x9, x10, x11, x12, x13, x14, x15 #) -> case unpackWord32X8# v2 of (# x16, x17, x18, x19, x20, x21, x22, x23 #) -> case unpackWord32X8# v3 of (# x24, x25, x26, x27, x28, x29, x30, x31 #) -> case unpackWord32X8# v4 of (# x32, x33, x34, x35, x36, x37, x38, x39 #) -> case unpackWord32X8# v5 of (# x40, x41, x42, x43, x44, x45, x46, x47 #) -> case unpackWord32X8# v6 of (# x48, x49, x50, x51, x52, x53, x54, x55 #) -> case unpackWord32X8# v7 of (# x56, x57, x58, x59, x60, x61, x62, x63 #) -> (W32# x0, W32# x1, W32# x2, W32# x3, W32# x4, W32# x5, W32# x6, W32# x7, W32# x8, W32# x9, W32# x10, W32# x11, W32# x12, W32# x13, W32# x14, W32# x15, W32# x16, W32# x17, W32# x18, W32# x19, W32# x20, W32# x21, W32# x22, W32# x23, W32# x24, W32# x25, W32# x26, W32# x27, W32# x28, W32# x29, W32# x30, W32# x31, W32# x32, W32# x33, W32# x34, W32# x35, W32# x36, W32# x37, W32# x38, W32# x39, W32# x40, W32# x41, W32# x42, W32# x43, W32# x44, W32# x45, W32# x46, W32# x47, W32# x48, W32# x49, W32# x50, W32# x51, W32# x52, W32# x53, W32# x54, W32# x55, W32# x56, W32# x57, W32# x58, W32# x59, W32# x60, W32# x61, W32# x62, W32# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Word32 where
  broadcast (W32# x) = let !v = broadcastWord32X8# x in MkWord32X64WithVec256 v v v v v v v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Word32 where
  selectF (MkBoolX64 !cond) (MkWord32X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) (MkWord32X64WithVec256 y0 y1 y2 y3 y4 y5 y6 y7) = MkWord32X64WithVec256 (selectWord32X8# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectWord32X8# (fromIntegral $ cond `unsafeShiftR` 8) x1 y1) (selectWord32X8# (fromIntegral $ cond `unsafeShiftR` 16) x2 y2) (selectWord32X8# (fromIntegral $ cond `unsafeShiftR` 24) x3 y3) (selectWord32X8# (fromIntegral $ cond `unsafeShiftR` 32) x4 y4) (selectWord32X8# (fromIntegral $ cond `unsafeShiftR` 40) x5 y5) (selectWord32X8# (fromIntegral $ cond `unsafeShiftR` 48) x6 y6) (selectWord32X8# (fromIntegral $ cond `unsafeShiftR` 56) x7 y7)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany Word32X8# [i0, i1, i2, i3, i4, i5, i6, i7], ShuffleMany Word32X8# [i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany Word32X8# [i16, i17, i18, i19, i20, i21, i22, i23], ShuffleMany Word32X8# [i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Word32X8# [i32, i33, i34, i35, i36, i37, i38, i39], ShuffleMany Word32X8# [i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany Word32X8# [i48, i49, i50, i51, i52, i53, i54, i55], ShuffleMany Word32X8# [i56, i57, i58, i59, i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Word32 where
  unaryShuffle (MkWord32X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; _ -> x7 } } in MkWord32X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany Word32X8# [i0, i1, i2, i3, i4, i5, i6, i7], ShuffleMany Word32X8# [i8, i9, i10, i11, i12, i13, i14, i15], ShuffleMany Word32X8# [i16, i17, i18, i19, i20, i21, i22, i23], ShuffleMany Word32X8# [i24, i25, i26, i27, i28, i29, i30, i31], ShuffleMany Word32X8# [i32, i33, i34, i35, i36, i37, i38, i39], ShuffleMany Word32X8# [i40, i41, i42, i43, i44, i45, i46, i47], ShuffleMany Word32X8# [i48, i49, i50, i51, i52, i53, i54, i55], ShuffleMany Word32X8# [i56, i57, i58, i59, i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Word32 where
  binaryShuffle (MkWord32X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7) (MkWord32X64WithVec256 x8 x9 x10 x11 x12 x13 x14 x15) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; _ -> x15 } } in MkWord32X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3, i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11, i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19, i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27, i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35, i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43, i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51, i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59, i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Word32 where
  eqF (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (eqWord32X8# u0 v0)) .|. (fromIntegral (eqWord32X8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (eqWord32X8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (eqWord32X8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (eqWord32X8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (eqWord32X8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (eqWord32X8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (eqWord32X8# u7 v7) `unsafeShiftL` 56)
  {-# INLINE eqF #-}
instance OrderedF X64 Word32 where
  ltF (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkBoolX64 $ (fromIntegral (ltWord32X8# u0 v0)) .|. (fromIntegral (ltWord32X8# u1 v1) `unsafeShiftL` 8) .|. (fromIntegral (ltWord32X8# u2 v2) `unsafeShiftL` 16) .|. (fromIntegral (ltWord32X8# u3 v3) `unsafeShiftL` 24) .|. (fromIntegral (ltWord32X8# u4 v4) `unsafeShiftL` 32) .|. (fromIntegral (ltWord32X8# u5 v5) `unsafeShiftL` 40) .|. (fromIntegral (ltWord32X8# u6 v6) `unsafeShiftL` 48) .|. (fromIntegral (ltWord32X8# u7 v7) `unsafeShiftL` 56)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Word32) where
  type MinMaxIsCompatibleWithOrd (X64 Word32) = ()
  min (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkWord32X64WithVec256 (minWord32X8# u0 v0) (minWord32X8# u1 v1) (minWord32X8# u2 v2) (minWord32X8# u3 v3) (minWord32X8# u4 v4) (minWord32X8# u5 v5) (minWord32X8# u6 v6) (minWord32X8# u7 v7)
  max (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkWord32X64WithVec256 (maxWord32X8# u0 v0) (maxWord32X8# u1 v1) (maxWord32X8# u2 v2) (maxWord32X8# u3 v3) (maxWord32X8# u4 v4) (maxWord32X8# u5 v5) (maxWord32X8# u6 v6) (maxWord32X8# u7 v7)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X64 Word32 where
  plusF (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkWord32X64WithVec256 (plusWord32X8# u0 v0) (plusWord32X8# u1 v1) (plusWord32X8# u2 v2) (plusWord32X8# u3 v3) (plusWord32X8# u4 v4) (plusWord32X8# u5 v5) (plusWord32X8# u6 v6) (plusWord32X8# u7 v7)
  minusF (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkWord32X64WithVec256 (minusWord32X8# u0 v0) (minusWord32X8# u1 v1) (minusWord32X8# u2 v2) (minusWord32X8# u3 v3) (minusWord32X8# u4 v4) (minusWord32X8# u5 v5) (minusWord32X8# u6 v6) (minusWord32X8# u7 v7)
  timesF (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkWord32X64WithVec256 (timesWord32X8# u0 v0) (timesWord32X8# u1 v1) (timesWord32X8# u2 v2) (timesWord32X8# u3 v3) (timesWord32X8# u4 v4) (timesWord32X8# u5 v5) (timesWord32X8# u6 v6) (timesWord32X8# u7 v7)
  -- Currently, there is no negateWord32X8#
  absF x = x
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE absF #-}
instance Boolean (X64 Word32) where
  (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) .&. (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkWord32X64WithVec256 (andWord32X8# u0 v0) (andWord32X8# u1 v1) (andWord32X8# u2 v2) (andWord32X8# u3 v3) (andWord32X8# u4 v4) (andWord32X8# u5 v5) (andWord32X8# u6 v6) (andWord32X8# u7 v7)
  (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) .|. (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkWord32X64WithVec256 (orWord32X8# u0 v0) (orWord32X8# u1 v1) (orWord32X8# u2 v2) (orWord32X8# u3 v3) (orWord32X8# u4 v4) (orWord32X8# u5 v5) (orWord32X8# u6 v6) (orWord32X8# u7 v7)
  xor (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = MkWord32X64WithVec256 (xorWord32X8# u0 v0) (xorWord32X8# u1 v1) (xorWord32X8# u2 v2) (xorWord32X8# u3 v3) (xorWord32X8# u4 v4) (xorWord32X8# u5 v5) (xorWord32X8# u6 v6) (xorWord32X8# u7 v7)
  complement (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) = MkWord32X64WithVec256 (complementWord32X8# u0) (complementWord32X8# u1) (complementWord32X8# u2) (complementWord32X8# u3) (complementWord32X8# u4) (complementWord32X8# u5) (complementWord32X8# u6) (complementWord32X8# u7)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X64 Word32) where
  shiftL (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (I# i) = MkWord32X64WithVec256 (shiftLWord32X8# u0 i) (shiftLWord32X8# u1 i) (shiftLWord32X8# u2 i) (shiftLWord32X8# u3 i) (shiftLWord32X8# u4 i) (shiftLWord32X8# u5 i) (shiftLWord32X8# u6 i) (shiftLWord32X8# u7 i)
  shiftR (MkWord32X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7) (I# i) = MkWord32X64WithVec256 (shiftRWord32X8# u0 i) (shiftRWord32X8# u1 i) (shiftRWord32X8# u2 i) (shiftRWord32X8# u3 i) (shiftRWord32X8# u4 i) (shiftRWord32X8# u5 i) (shiftRWord32X8# u6 i) (shiftRWord32X8# u7 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X64 Word32 where
  enumFromZero = MkWord32X64WithVec256 (packWord32X8# (# 0#Word32, 1#Word32, 2#Word32, 3#Word32, 4#Word32, 5#Word32, 6#Word32, 7#Word32 #)) (packWord32X8# (# 8#Word32, 9#Word32, 10#Word32, 11#Word32, 12#Word32, 13#Word32, 14#Word32, 15#Word32 #)) (packWord32X8# (# 16#Word32, 17#Word32, 18#Word32, 19#Word32, 20#Word32, 21#Word32, 22#Word32, 23#Word32 #)) (packWord32X8# (# 24#Word32, 25#Word32, 26#Word32, 27#Word32, 28#Word32, 29#Word32, 30#Word32, 31#Word32 #)) (packWord32X8# (# 32#Word32, 33#Word32, 34#Word32, 35#Word32, 36#Word32, 37#Word32, 38#Word32, 39#Word32 #)) (packWord32X8# (# 40#Word32, 41#Word32, 42#Word32, 43#Word32, 44#Word32, 45#Word32, 46#Word32, 47#Word32 #)) (packWord32X8# (# 48#Word32, 49#Word32, 50#Word32, 51#Word32, 52#Word32, 53#Word32, 54#Word32, 55#Word32 #)) (packWord32X8# (# 56#Word32, 57#Word32, 58#Word32, 59#Word32, 60#Word32, 61#Word32, 62#Word32, 63#Word32 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Word32 where
  indexByteArraySIMD# ba i = MkWord32X64WithVec256 (indexWord32ArrayAsWord32X8# ba i) (indexWord32ArrayAsWord32X8# ba (i +# 8#)) (indexWord32ArrayAsWord32X8# ba (i +# 16#)) (indexWord32ArrayAsWord32X8# ba (i +# 24#)) (indexWord32ArrayAsWord32X8# ba (i +# 32#)) (indexWord32ArrayAsWord32X8# ba (i +# 40#)) (indexWord32ArrayAsWord32X8# ba (i +# 48#)) (indexWord32ArrayAsWord32X8# ba (i +# 56#))
  readByteArraySIMD# mba i s0 = case readWord32ArrayAsWord32X8# mba i s0 of (# s1, v0 #) -> case readWord32ArrayAsWord32X8# mba (i +# 8#) s1 of (# s2, v1 #) -> case readWord32ArrayAsWord32X8# mba (i +# 16#) s2 of (# s3, v2 #) -> case readWord32ArrayAsWord32X8# mba (i +# 24#) s3 of (# s4, v3 #) -> case readWord32ArrayAsWord32X8# mba (i +# 32#) s4 of (# s5, v4 #) -> case readWord32ArrayAsWord32X8# mba (i +# 40#) s5 of (# s6, v5 #) -> case readWord32ArrayAsWord32X8# mba (i +# 48#) s6 of (# s7, v6 #) -> case readWord32ArrayAsWord32X8# mba (i +# 56#) s7 of (# s8, v7 #) -> (# s8, MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 #)
  writeByteArraySIMD# mba i (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) s0 = case writeWord32ArrayAsWord32X8# mba i v0 s0 of s1 -> case writeWord32ArrayAsWord32X8# mba (i +# 8#) v1 s1 of s2 -> case writeWord32ArrayAsWord32X8# mba (i +# 16#) v2 s2 of s3 -> case writeWord32ArrayAsWord32X8# mba (i +# 24#) v3 s3 of s4 -> case writeWord32ArrayAsWord32X8# mba (i +# 32#) v4 s4 of s5 -> case writeWord32ArrayAsWord32X8# mba (i +# 40#) v5 s5 of s6 -> case writeWord32ArrayAsWord32X8# mba (i +# 48#) v6 s6 of s7 -> writeWord32ArrayAsWord32X8# mba (i +# 56#) v7 s7
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Word32 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readWord32OffAddrAsWord32X8# addr i s0 of (# s1, v0 #) -> case readWord32OffAddrAsWord32X8# addr (i +# 8#) s1 of (# s2, v1 #) -> case readWord32OffAddrAsWord32X8# addr (i +# 16#) s2 of (# s3, v2 #) -> case readWord32OffAddrAsWord32X8# addr (i +# 24#) s3 of (# s4, v3 #) -> case readWord32OffAddrAsWord32X8# addr (i +# 32#) s4 of (# s5, v4 #) -> case readWord32OffAddrAsWord32X8# addr (i +# 40#) s5 of (# s6, v5 #) -> case readWord32OffAddrAsWord32X8# addr (i +# 48#) s6 of (# s7, v6 #) -> case readWord32OffAddrAsWord32X8# addr (i +# 56#) s7 of (# s8, v7 #) -> (# s8, MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord32X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7) = IO (\s0 -> case writeWord32OffAddrAsWord32X8# addr i v0 s0 of s1 -> case writeWord32OffAddrAsWord32X8# addr (i +# 8#) v1 s1 of s2 -> case writeWord32OffAddrAsWord32X8# addr (i +# 16#) v2 s2 of s3 -> case writeWord32OffAddrAsWord32X8# addr (i +# 24#) v3 s3 of s4 -> case writeWord32OffAddrAsWord32X8# addr (i +# 32#) v4 s4 of s5 -> case writeWord32OffAddrAsWord32X8# addr (i +# 40#) v5 s5 of s6 -> case writeWord32OffAddrAsWord32X8# addr (i +# 48#) v6 s6 of s7 -> case writeWord32OffAddrAsWord32X8# addr (i +# 56#) v7 s7 of s8 -> (# s8, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X64 Word64 = MkWord64X64WithVec256 Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4# Word64X4#
instance PackX64 X64 Word64 where
  mkX64 (W64# x0) (W64# x1) (W64# x2) (W64# x3) (W64# x4) (W64# x5) (W64# x6) (W64# x7) (W64# x8) (W64# x9) (W64# x10) (W64# x11) (W64# x12) (W64# x13) (W64# x14) (W64# x15) (W64# x16) (W64# x17) (W64# x18) (W64# x19) (W64# x20) (W64# x21) (W64# x22) (W64# x23) (W64# x24) (W64# x25) (W64# x26) (W64# x27) (W64# x28) (W64# x29) (W64# x30) (W64# x31) (W64# x32) (W64# x33) (W64# x34) (W64# x35) (W64# x36) (W64# x37) (W64# x38) (W64# x39) (W64# x40) (W64# x41) (W64# x42) (W64# x43) (W64# x44) (W64# x45) (W64# x46) (W64# x47) (W64# x48) (W64# x49) (W64# x50) (W64# x51) (W64# x52) (W64# x53) (W64# x54) (W64# x55) (W64# x56) (W64# x57) (W64# x58) (W64# x59) (W64# x60) (W64# x61) (W64# x62) (W64# x63) = MkWord64X64WithVec256 (packWord64X4# (# x0, x1, x2, x3 #)) (packWord64X4# (# x4, x5, x6, x7 #)) (packWord64X4# (# x8, x9, x10, x11 #)) (packWord64X4# (# x12, x13, x14, x15 #)) (packWord64X4# (# x16, x17, x18, x19 #)) (packWord64X4# (# x20, x21, x22, x23 #)) (packWord64X4# (# x24, x25, x26, x27 #)) (packWord64X4# (# x28, x29, x30, x31 #)) (packWord64X4# (# x32, x33, x34, x35 #)) (packWord64X4# (# x36, x37, x38, x39 #)) (packWord64X4# (# x40, x41, x42, x43 #)) (packWord64X4# (# x44, x45, x46, x47 #)) (packWord64X4# (# x48, x49, x50, x51 #)) (packWord64X4# (# x52, x53, x54, x55 #)) (packWord64X4# (# x56, x57, x58, x59 #)) (packWord64X4# (# x60, x61, x62, x63 #))
  unpackX64 (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = case unpackWord64X4# v0 of (# x0, x1, x2, x3 #) -> case unpackWord64X4# v1 of (# x4, x5, x6, x7 #) -> case unpackWord64X4# v2 of (# x8, x9, x10, x11 #) -> case unpackWord64X4# v3 of (# x12, x13, x14, x15 #) -> case unpackWord64X4# v4 of (# x16, x17, x18, x19 #) -> case unpackWord64X4# v5 of (# x20, x21, x22, x23 #) -> case unpackWord64X4# v6 of (# x24, x25, x26, x27 #) -> case unpackWord64X4# v7 of (# x28, x29, x30, x31 #) -> case unpackWord64X4# v8 of (# x32, x33, x34, x35 #) -> case unpackWord64X4# v9 of (# x36, x37, x38, x39 #) -> case unpackWord64X4# v10 of (# x40, x41, x42, x43 #) -> case unpackWord64X4# v11 of (# x44, x45, x46, x47 #) -> case unpackWord64X4# v12 of (# x48, x49, x50, x51 #) -> case unpackWord64X4# v13 of (# x52, x53, x54, x55 #) -> case unpackWord64X4# v14 of (# x56, x57, x58, x59 #) -> case unpackWord64X4# v15 of (# x60, x61, x62, x63 #) -> (W64# x0, W64# x1, W64# x2, W64# x3, W64# x4, W64# x5, W64# x6, W64# x7, W64# x8, W64# x9, W64# x10, W64# x11, W64# x12, W64# x13, W64# x14, W64# x15, W64# x16, W64# x17, W64# x18, W64# x19, W64# x20, W64# x21, W64# x22, W64# x23, W64# x24, W64# x25, W64# x26, W64# x27, W64# x28, W64# x29, W64# x30, W64# x31, W64# x32, W64# x33, W64# x34, W64# x35, W64# x36, W64# x37, W64# x38, W64# x39, W64# x40, W64# x41, W64# x42, W64# x43, W64# x44, W64# x45, W64# x46, W64# x47, W64# x48, W64# x49, W64# x50, W64# x51, W64# x52, W64# x53, W64# x54, W64# x55, W64# x56, W64# x57, W64# x58, W64# x59, W64# x60, W64# x61, W64# x62, W64# x63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Word64 where
  broadcast (W64# x) = let !v = broadcastWord64X4# x in MkWord64X64WithVec256 v v v v v v v v v v v v v v v v
  {-# INLINE broadcast #-}
instance SelectableF X64 Word64 where
  selectF (MkBoolX64 !cond) (MkWord64X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) (MkWord64X64WithVec256 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15) = MkWord64X64WithVec256 (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 0) x0 y0) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 4) x1 y1) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 8) x2 y2) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 12) x3 y3) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 16) x4 y4) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 20) x5 y5) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 24) x6 y6) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 28) x7 y7) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 32) x8 y8) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 36) x9 y9) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 40) x10 y10) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 44) x11 y11) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 48) x12 y12) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 52) x13 y13) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 56) x14 y14) (selectWord64X4# (fromIntegral $ cond `unsafeShiftR` 60) x15 y15)
  {-# INLINE selectF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64, ShuffleMany Word64X4# [i0, i1, i2, i3], ShuffleMany Word64X4# [i4, i5, i6, i7], ShuffleMany Word64X4# [i8, i9, i10, i11], ShuffleMany Word64X4# [i12, i13, i14, i15], ShuffleMany Word64X4# [i16, i17, i18, i19], ShuffleMany Word64X4# [i20, i21, i22, i23], ShuffleMany Word64X4# [i24, i25, i26, i27], ShuffleMany Word64X4# [i28, i29, i30, i31], ShuffleMany Word64X4# [i32, i33, i34, i35], ShuffleMany Word64X4# [i36, i37, i38, i39], ShuffleMany Word64X4# [i40, i41, i42, i43], ShuffleMany Word64X4# [i44, i45, i46, i47], ShuffleMany Word64X4# [i48, i49, i50, i51], ShuffleMany Word64X4# [i52, i53, i54, i55], ShuffleMany Word64X4# [i56, i57, i58, i59], ShuffleMany Word64X4# [i60, i61, i62, i63]) => UnaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Word64 where
  unaryShuffle (MkWord64X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; _ -> x15 } } in MkWord64X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3] sources) (shuffleMany# @_ @_ @[i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11] sources) (shuffleMany# @_ @_ @[i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19] sources) (shuffleMany# @_ @_ @[i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27] sources) (shuffleMany# @_ @_ @[i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35] sources) (shuffleMany# @_ @_ @[i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43] sources) (shuffleMany# @_ @_ @[i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51] sources) (shuffleMany# @_ @_ @[i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59] sources) (shuffleMany# @_ @_ @[i60, i61, i62, i63] sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128, ShuffleMany Word64X4# [i0, i1, i2, i3], ShuffleMany Word64X4# [i4, i5, i6, i7], ShuffleMany Word64X4# [i8, i9, i10, i11], ShuffleMany Word64X4# [i12, i13, i14, i15], ShuffleMany Word64X4# [i16, i17, i18, i19], ShuffleMany Word64X4# [i20, i21, i22, i23], ShuffleMany Word64X4# [i24, i25, i26, i27], ShuffleMany Word64X4# [i28, i29, i30, i31], ShuffleMany Word64X4# [i32, i33, i34, i35], ShuffleMany Word64X4# [i36, i37, i38, i39], ShuffleMany Word64X4# [i40, i41, i42, i43], ShuffleMany Word64X4# [i44, i45, i46, i47], ShuffleMany Word64X4# [i48, i49, i50, i51], ShuffleMany Word64X4# [i52, i53, i54, i55], ShuffleMany Word64X4# [i56, i57, i58, i59], ShuffleMany Word64X4# [i60, i61, i62, i63]) => BinaryShuffleT [i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 Word64 where
  binaryShuffle (MkWord64X64WithVec256 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15) (MkWord64X64WithVec256 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; 3 -> x3; 4 -> x4; 5 -> x5; 6 -> x6; 7 -> x7; 8 -> x8; 9 -> x9; 10 -> x10; 11 -> x11; 12 -> x12; 13 -> x13; 14 -> x14; 15 -> x15; 16 -> x16; 17 -> x17; 18 -> x18; 19 -> x19; 20 -> x20; 21 -> x21; 22 -> x22; 23 -> x23; 24 -> x24; 25 -> x25; 26 -> x26; 27 -> x27; 28 -> x28; 29 -> x29; 30 -> x30; _ -> x31 } } in MkWord64X64WithVec256 (shuffleMany# @_ @_ @[i0, i1, i2, i3] sources) (shuffleMany# @_ @_ @[i4, i5, i6, i7] sources) (shuffleMany# @_ @_ @[i8, i9, i10, i11] sources) (shuffleMany# @_ @_ @[i12, i13, i14, i15] sources) (shuffleMany# @_ @_ @[i16, i17, i18, i19] sources) (shuffleMany# @_ @_ @[i20, i21, i22, i23] sources) (shuffleMany# @_ @_ @[i24, i25, i26, i27] sources) (shuffleMany# @_ @_ @[i28, i29, i30, i31] sources) (shuffleMany# @_ @_ @[i32, i33, i34, i35] sources) (shuffleMany# @_ @_ @[i36, i37, i38, i39] sources) (shuffleMany# @_ @_ @[i40, i41, i42, i43] sources) (shuffleMany# @_ @_ @[i44, i45, i46, i47] sources) (shuffleMany# @_ @_ @[i48, i49, i50, i51] sources) (shuffleMany# @_ @_ @[i52, i53, i54, i55] sources) (shuffleMany# @_ @_ @[i56, i57, i58, i59] sources) (shuffleMany# @_ @_ @[i60, i61, i62, i63] sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X64 Word64 where
  eqF (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (eqWord64X4# u0 v0)) .|. (fromIntegral (eqWord64X4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (eqWord64X4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (eqWord64X4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (eqWord64X4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (eqWord64X4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (eqWord64X4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (eqWord64X4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (eqWord64X4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (eqWord64X4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (eqWord64X4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (eqWord64X4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (eqWord64X4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (eqWord64X4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (eqWord64X4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (eqWord64X4# u15 v15) `unsafeShiftL` 60)
  {-# INLINE eqF #-}
instance OrderedF X64 Word64 where
  ltF (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkBoolX64 $ (fromIntegral (ltWord64X4# u0 v0)) .|. (fromIntegral (ltWord64X4# u1 v1) `unsafeShiftL` 4) .|. (fromIntegral (ltWord64X4# u2 v2) `unsafeShiftL` 8) .|. (fromIntegral (ltWord64X4# u3 v3) `unsafeShiftL` 12) .|. (fromIntegral (ltWord64X4# u4 v4) `unsafeShiftL` 16) .|. (fromIntegral (ltWord64X4# u5 v5) `unsafeShiftL` 20) .|. (fromIntegral (ltWord64X4# u6 v6) `unsafeShiftL` 24) .|. (fromIntegral (ltWord64X4# u7 v7) `unsafeShiftL` 28) .|. (fromIntegral (ltWord64X4# u8 v8) `unsafeShiftL` 32) .|. (fromIntegral (ltWord64X4# u9 v9) `unsafeShiftL` 36) .|. (fromIntegral (ltWord64X4# u10 v10) `unsafeShiftL` 40) .|. (fromIntegral (ltWord64X4# u11 v11) `unsafeShiftL` 44) .|. (fromIntegral (ltWord64X4# u12 v12) `unsafeShiftL` 48) .|. (fromIntegral (ltWord64X4# u13 v13) `unsafeShiftL` 52) .|. (fromIntegral (ltWord64X4# u14 v14) `unsafeShiftL` 56) .|. (fromIntegral (ltWord64X4# u15 v15) `unsafeShiftL` 60)
  leF !x !y = B.complement (ltF y x)
  gtF !x !y = ltF y x
  geF !x !y = B.complement (ltF x y)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X64 Word64) where
  type MinMaxIsCompatibleWithOrd (X64 Word64) = ()
  min (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkWord64X64WithVec256 (minWord64X4# u0 v0) (minWord64X4# u1 v1) (minWord64X4# u2 v2) (minWord64X4# u3 v3) (minWord64X4# u4 v4) (minWord64X4# u5 v5) (minWord64X4# u6 v6) (minWord64X4# u7 v7) (minWord64X4# u8 v8) (minWord64X4# u9 v9) (minWord64X4# u10 v10) (minWord64X4# u11 v11) (minWord64X4# u12 v12) (minWord64X4# u13 v13) (minWord64X4# u14 v14) (minWord64X4# u15 v15)
  max (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkWord64X64WithVec256 (maxWord64X4# u0 v0) (maxWord64X4# u1 v1) (maxWord64X4# u2 v2) (maxWord64X4# u3 v3) (maxWord64X4# u4 v4) (maxWord64X4# u5 v5) (maxWord64X4# u6 v6) (maxWord64X4# u7 v7) (maxWord64X4# u8 v8) (maxWord64X4# u9 v9) (maxWord64X4# u10 v10) (maxWord64X4# u11 v11) (maxWord64X4# u12 v12) (maxWord64X4# u13 v13) (maxWord64X4# u14 v14) (maxWord64X4# u15 v15)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X64 Word64 where
  plusF (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkWord64X64WithVec256 (plusWord64X4# u0 v0) (plusWord64X4# u1 v1) (plusWord64X4# u2 v2) (plusWord64X4# u3 v3) (plusWord64X4# u4 v4) (plusWord64X4# u5 v5) (plusWord64X4# u6 v6) (plusWord64X4# u7 v7) (plusWord64X4# u8 v8) (plusWord64X4# u9 v9) (plusWord64X4# u10 v10) (plusWord64X4# u11 v11) (plusWord64X4# u12 v12) (plusWord64X4# u13 v13) (plusWord64X4# u14 v14) (plusWord64X4# u15 v15)
  minusF (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkWord64X64WithVec256 (minusWord64X4# u0 v0) (minusWord64X4# u1 v1) (minusWord64X4# u2 v2) (minusWord64X4# u3 v3) (minusWord64X4# u4 v4) (minusWord64X4# u5 v5) (minusWord64X4# u6 v6) (minusWord64X4# u7 v7) (minusWord64X4# u8 v8) (minusWord64X4# u9 v9) (minusWord64X4# u10 v10) (minusWord64X4# u11 v11) (minusWord64X4# u12 v12) (minusWord64X4# u13 v13) (minusWord64X4# u14 v14) (minusWord64X4# u15 v15)
  timesF (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkWord64X64WithVec256 (timesWord64X4# u0 v0) (timesWord64X4# u1 v1) (timesWord64X4# u2 v2) (timesWord64X4# u3 v3) (timesWord64X4# u4 v4) (timesWord64X4# u5 v5) (timesWord64X4# u6 v6) (timesWord64X4# u7 v7) (timesWord64X4# u8 v8) (timesWord64X4# u9 v9) (timesWord64X4# u10 v10) (timesWord64X4# u11 v11) (timesWord64X4# u12 v12) (timesWord64X4# u13 v13) (timesWord64X4# u14 v14) (timesWord64X4# u15 v15)
  -- Currently, there is no negateWord64X4#
  absF x = x
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE absF #-}
instance Boolean (X64 Word64) where
  (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) .&. (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkWord64X64WithVec256 (andWord64X4# u0 v0) (andWord64X4# u1 v1) (andWord64X4# u2 v2) (andWord64X4# u3 v3) (andWord64X4# u4 v4) (andWord64X4# u5 v5) (andWord64X4# u6 v6) (andWord64X4# u7 v7) (andWord64X4# u8 v8) (andWord64X4# u9 v9) (andWord64X4# u10 v10) (andWord64X4# u11 v11) (andWord64X4# u12 v12) (andWord64X4# u13 v13) (andWord64X4# u14 v14) (andWord64X4# u15 v15)
  (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) .|. (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkWord64X64WithVec256 (orWord64X4# u0 v0) (orWord64X4# u1 v1) (orWord64X4# u2 v2) (orWord64X4# u3 v3) (orWord64X4# u4 v4) (orWord64X4# u5 v5) (orWord64X4# u6 v6) (orWord64X4# u7 v7) (orWord64X4# u8 v8) (orWord64X4# u9 v9) (orWord64X4# u10 v10) (orWord64X4# u11 v11) (orWord64X4# u12 v12) (orWord64X4# u13 v13) (orWord64X4# u14 v14) (orWord64X4# u15 v15)
  xor (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = MkWord64X64WithVec256 (xorWord64X4# u0 v0) (xorWord64X4# u1 v1) (xorWord64X4# u2 v2) (xorWord64X4# u3 v3) (xorWord64X4# u4 v4) (xorWord64X4# u5 v5) (xorWord64X4# u6 v6) (xorWord64X4# u7 v7) (xorWord64X4# u8 v8) (xorWord64X4# u9 v9) (xorWord64X4# u10 v10) (xorWord64X4# u11 v11) (xorWord64X4# u12 v12) (xorWord64X4# u13 v13) (xorWord64X4# u14 v14) (xorWord64X4# u15 v15)
  complement (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) = MkWord64X64WithVec256 (complementWord64X4# u0) (complementWord64X4# u1) (complementWord64X4# u2) (complementWord64X4# u3) (complementWord64X4# u4) (complementWord64X4# u5) (complementWord64X4# u6) (complementWord64X4# u7) (complementWord64X4# u8) (complementWord64X4# u9) (complementWord64X4# u10) (complementWord64X4# u11) (complementWord64X4# u12) (complementWord64X4# u13) (complementWord64X4# u14) (complementWord64X4# u15)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X64 Word64) where
  shiftL (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (I# i) = MkWord64X64WithVec256 (shiftLWord64X4# u0 i) (shiftLWord64X4# u1 i) (shiftLWord64X4# u2 i) (shiftLWord64X4# u3 i) (shiftLWord64X4# u4 i) (shiftLWord64X4# u5 i) (shiftLWord64X4# u6 i) (shiftLWord64X4# u7 i) (shiftLWord64X4# u8 i) (shiftLWord64X4# u9 i) (shiftLWord64X4# u10 i) (shiftLWord64X4# u11 i) (shiftLWord64X4# u12 i) (shiftLWord64X4# u13 i) (shiftLWord64X4# u14 i) (shiftLWord64X4# u15 i)
  shiftR (MkWord64X64WithVec256 u0 u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15) (I# i) = MkWord64X64WithVec256 (shiftRWord64X4# u0 i) (shiftRWord64X4# u1 i) (shiftRWord64X4# u2 i) (shiftRWord64X4# u3 i) (shiftRWord64X4# u4 i) (shiftRWord64X4# u5 i) (shiftRWord64X4# u6 i) (shiftRWord64X4# u7 i) (shiftRWord64X4# u8 i) (shiftRWord64X4# u9 i) (shiftRWord64X4# u10 i) (shiftRWord64X4# u11 i) (shiftRWord64X4# u12 i) (shiftRWord64X4# u13 i) (shiftRWord64X4# u14 i) (shiftRWord64X4# u15 i)
  {-# INLINE shiftL #-}
  {-# INLINE shiftR #-}
instance EnumFromZero_ X64 Word64 where
  enumFromZero = MkWord64X64WithVec256 (packWord64X4# (# 0#Word64, 1#Word64, 2#Word64, 3#Word64 #)) (packWord64X4# (# 4#Word64, 5#Word64, 6#Word64, 7#Word64 #)) (packWord64X4# (# 8#Word64, 9#Word64, 10#Word64, 11#Word64 #)) (packWord64X4# (# 12#Word64, 13#Word64, 14#Word64, 15#Word64 #)) (packWord64X4# (# 16#Word64, 17#Word64, 18#Word64, 19#Word64 #)) (packWord64X4# (# 20#Word64, 21#Word64, 22#Word64, 23#Word64 #)) (packWord64X4# (# 24#Word64, 25#Word64, 26#Word64, 27#Word64 #)) (packWord64X4# (# 28#Word64, 29#Word64, 30#Word64, 31#Word64 #)) (packWord64X4# (# 32#Word64, 33#Word64, 34#Word64, 35#Word64 #)) (packWord64X4# (# 36#Word64, 37#Word64, 38#Word64, 39#Word64 #)) (packWord64X4# (# 40#Word64, 41#Word64, 42#Word64, 43#Word64 #)) (packWord64X4# (# 44#Word64, 45#Word64, 46#Word64, 47#Word64 #)) (packWord64X4# (# 48#Word64, 49#Word64, 50#Word64, 51#Word64 #)) (packWord64X4# (# 52#Word64, 53#Word64, 54#Word64, 55#Word64 #)) (packWord64X4# (# 56#Word64, 57#Word64, 58#Word64, 59#Word64 #)) (packWord64X4# (# 60#Word64, 61#Word64, 62#Word64, 63#Word64 #))
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X64 Word64 where
  indexByteArraySIMD# ba i = MkWord64X64WithVec256 (indexWord64ArrayAsWord64X4# ba i) (indexWord64ArrayAsWord64X4# ba (i +# 4#)) (indexWord64ArrayAsWord64X4# ba (i +# 8#)) (indexWord64ArrayAsWord64X4# ba (i +# 12#)) (indexWord64ArrayAsWord64X4# ba (i +# 16#)) (indexWord64ArrayAsWord64X4# ba (i +# 20#)) (indexWord64ArrayAsWord64X4# ba (i +# 24#)) (indexWord64ArrayAsWord64X4# ba (i +# 28#)) (indexWord64ArrayAsWord64X4# ba (i +# 32#)) (indexWord64ArrayAsWord64X4# ba (i +# 36#)) (indexWord64ArrayAsWord64X4# ba (i +# 40#)) (indexWord64ArrayAsWord64X4# ba (i +# 44#)) (indexWord64ArrayAsWord64X4# ba (i +# 48#)) (indexWord64ArrayAsWord64X4# ba (i +# 52#)) (indexWord64ArrayAsWord64X4# ba (i +# 56#)) (indexWord64ArrayAsWord64X4# ba (i +# 60#))
  readByteArraySIMD# mba i s0 = case readWord64ArrayAsWord64X4# mba i s0 of (# s1, v0 #) -> case readWord64ArrayAsWord64X4# mba (i +# 4#) s1 of (# s2, v1 #) -> case readWord64ArrayAsWord64X4# mba (i +# 8#) s2 of (# s3, v2 #) -> case readWord64ArrayAsWord64X4# mba (i +# 12#) s3 of (# s4, v3 #) -> case readWord64ArrayAsWord64X4# mba (i +# 16#) s4 of (# s5, v4 #) -> case readWord64ArrayAsWord64X4# mba (i +# 20#) s5 of (# s6, v5 #) -> case readWord64ArrayAsWord64X4# mba (i +# 24#) s6 of (# s7, v6 #) -> case readWord64ArrayAsWord64X4# mba (i +# 28#) s7 of (# s8, v7 #) -> case readWord64ArrayAsWord64X4# mba (i +# 32#) s8 of (# s9, v8 #) -> case readWord64ArrayAsWord64X4# mba (i +# 36#) s9 of (# s10, v9 #) -> case readWord64ArrayAsWord64X4# mba (i +# 40#) s10 of (# s11, v10 #) -> case readWord64ArrayAsWord64X4# mba (i +# 44#) s11 of (# s12, v11 #) -> case readWord64ArrayAsWord64X4# mba (i +# 48#) s12 of (# s13, v12 #) -> case readWord64ArrayAsWord64X4# mba (i +# 52#) s13 of (# s14, v13 #) -> case readWord64ArrayAsWord64X4# mba (i +# 56#) s14 of (# s15, v14 #) -> case readWord64ArrayAsWord64X4# mba (i +# 60#) s15 of (# s16, v15 #) -> (# s16, MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 #)
  writeByteArraySIMD# mba i (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) s0 = case writeWord64ArrayAsWord64X4# mba i v0 s0 of s1 -> case writeWord64ArrayAsWord64X4# mba (i +# 4#) v1 s1 of s2 -> case writeWord64ArrayAsWord64X4# mba (i +# 8#) v2 s2 of s3 -> case writeWord64ArrayAsWord64X4# mba (i +# 12#) v3 s3 of s4 -> case writeWord64ArrayAsWord64X4# mba (i +# 16#) v4 s4 of s5 -> case writeWord64ArrayAsWord64X4# mba (i +# 20#) v5 s5 of s6 -> case writeWord64ArrayAsWord64X4# mba (i +# 24#) v6 s6 of s7 -> case writeWord64ArrayAsWord64X4# mba (i +# 28#) v7 s7 of s8 -> case writeWord64ArrayAsWord64X4# mba (i +# 32#) v8 s8 of s9 -> case writeWord64ArrayAsWord64X4# mba (i +# 36#) v9 s9 of s10 -> case writeWord64ArrayAsWord64X4# mba (i +# 40#) v10 s10 of s11 -> case writeWord64ArrayAsWord64X4# mba (i +# 44#) v11 s11 of s12 -> case writeWord64ArrayAsWord64X4# mba (i +# 48#) v12 s12 of s13 -> case writeWord64ArrayAsWord64X4# mba (i +# 52#) v13 s13 of s14 -> case writeWord64ArrayAsWord64X4# mba (i +# 56#) v14 s14 of s15 -> writeWord64ArrayAsWord64X4# mba (i +# 60#) v15 s15
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X64 Word64 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case readWord64OffAddrAsWord64X4# addr i s0 of (# s1, v0 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 4#) s1 of (# s2, v1 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 8#) s2 of (# s3, v2 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 12#) s3 of (# s4, v3 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 16#) s4 of (# s5, v4 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 20#) s5 of (# s6, v5 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 24#) s6 of (# s7, v6 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 28#) s7 of (# s8, v7 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 32#) s8 of (# s9, v8 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 36#) s9 of (# s10, v9 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 40#) s10 of (# s11, v10 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 44#) s11 of (# s12, v11 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 48#) s12 of (# s13, v12 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 52#) s13 of (# s14, v13 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 56#) s14 of (# s15, v14 #) -> case readWord64OffAddrAsWord64X4# addr (i +# 60#) s15 of (# s16, v15 #) -> (# s16, MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15 #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord64X64WithVec256 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15) = IO (\s0 -> case writeWord64OffAddrAsWord64X4# addr i v0 s0 of s1 -> case writeWord64OffAddrAsWord64X4# addr (i +# 4#) v1 s1 of s2 -> case writeWord64OffAddrAsWord64X4# addr (i +# 8#) v2 s2 of s3 -> case writeWord64OffAddrAsWord64X4# addr (i +# 12#) v3 s3 of s4 -> case writeWord64OffAddrAsWord64X4# addr (i +# 16#) v4 s4 of s5 -> case writeWord64OffAddrAsWord64X4# addr (i +# 20#) v5 s5 of s6 -> case writeWord64OffAddrAsWord64X4# addr (i +# 24#) v6 s6 of s7 -> case writeWord64OffAddrAsWord64X4# addr (i +# 28#) v7 s7 of s8 -> case writeWord64OffAddrAsWord64X4# addr (i +# 32#) v8 s8 of s9 -> case writeWord64OffAddrAsWord64X4# addr (i +# 36#) v9 s9 of s10 -> case writeWord64OffAddrAsWord64X4# addr (i +# 40#) v10 s10 of s11 -> case writeWord64OffAddrAsWord64X4# addr (i +# 44#) v11 s11 of s12 -> case writeWord64OffAddrAsWord64X4# addr (i +# 48#) v12 s12 of s13 -> case writeWord64OffAddrAsWord64X4# addr (i +# 52#) v13 s13 of s14 -> case writeWord64OffAddrAsWord64X4# addr (i +# 56#) v14 s14 of s15 -> case writeWord64OffAddrAsWord64X4# addr (i +# 60#) v15 s15 of s16 -> (# s16, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
newtype instance X64 (Sum a) = MkSumX64 (X64 a)
instance PackX64 X64 a => PackX64 X64 (Sum a) where
  mkX64 = coerce (mkX64 @X64 @a)
  unpackX64 = coerce (unpackX64 @X64 @a)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (Sum a) where
  broadcast = coerce (broadcast @X64 @a)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (Sum a) where
  selectF = coerce (selectF @X64 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (Sum a) where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (Sum a) where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X64 (Product a) = MkProductX64 (X64 a)
instance PackX64 X64 a => PackX64 X64 (Product a) where
  mkX64 = coerce (mkX64 @X64 @a)
  unpackX64 = coerce (unpackX64 @X64 @a)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (Product a) where
  broadcast = coerce (broadcast @X64 @a)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (Product a) where
  selectF = coerce (selectF @X64 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (Product a) where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (Product a) where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X64 (Min a) = MkMinX64 (X64 a)
instance PackX64 X64 a => PackX64 X64 (Min a) where
  mkX64 = coerce (mkX64 @X64 @a)
  unpackX64 = coerce (unpackX64 @X64 @a)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (Min a) where
  broadcast = coerce (broadcast @X64 @a)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (Min a) where
  selectF = coerce (selectF @X64 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (Min a) where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (Min a) where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X64 (Max a) = MkMaxX64 (X64 a)
instance PackX64 X64 a => PackX64 X64 (Max a) where
  mkX64 = coerce (mkX64 @X64 @a)
  unpackX64 = coerce (unpackX64 @X64 @a)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (Max a) where
  broadcast = coerce (broadcast @X64 @a)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (Max a) where
  selectF = coerce (selectF @X64 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (Max a) where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (Max a) where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X64 (IEEEMin a) = MkIEEEMinX64 (X64 a)
instance PackX64 X64 a => PackX64 X64 (IEEEMin a) where
  mkX64 = coerce (mkX64 @X64 @a)
  unpackX64 = coerce (unpackX64 @X64 @a)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (IEEEMin a) where
  broadcast = coerce (broadcast @X64 @a)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (IEEEMin a) where
  selectF = coerce (selectF @X64 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (IEEEMin a) where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (IEEEMin a) where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X64 (IEEEMax a) = MkIEEEMaxX64 (X64 a)
instance PackX64 X64 a => PackX64 X64 (IEEEMax a) where
  mkX64 = coerce (mkX64 @X64 @a)
  unpackX64 = coerce (unpackX64 @X64 @a)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (IEEEMax a) where
  broadcast = coerce (broadcast @X64 @a)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (IEEEMax a) where
  selectF = coerce (selectF @X64 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (IEEEMax a) where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (IEEEMax a) where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X64 (MinimumNumber a) = MkMinimumNumberX64 (X64 a)
instance PackX64 X64 a => PackX64 X64 (MinimumNumber a) where
  mkX64 = coerce (mkX64 @X64 @a)
  unpackX64 = coerce (unpackX64 @X64 @a)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (MinimumNumber a) where
  broadcast = coerce (broadcast @X64 @a)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (MinimumNumber a) where
  selectF = coerce (selectF @X64 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (MinimumNumber a) where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (MinimumNumber a) where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X64 (MaximumNumber a) = MkMaximumNumberX64 (X64 a)
instance PackX64 X64 a => PackX64 X64 (MaximumNumber a) where
  mkX64 = coerce (mkX64 @X64 @a)
  unpackX64 = coerce (unpackX64 @X64 @a)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (MaximumNumber a) where
  broadcast = coerce (broadcast @X64 @a)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (MaximumNumber a) where
  selectF = coerce (selectF @X64 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (MaximumNumber a) where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (MaximumNumber a) where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X64 All = MkAllX64 (X64 Bool)
instance PackX64 X64 Bool => PackX64 X64 All where
  mkX64 = coerce (mkX64 @X64 @Bool)
  unpackX64 = coerce (unpackX64 @X64 @Bool)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Bool => Broadcast X64 All where
  broadcast = coerce (broadcast @X64 @Bool)
  {-# INLINE broadcast #-}
instance SelectableF X64 Bool => SelectableF X64 All where
  selectF = coerce (selectF @X64 @Bool)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 Bool => UnaryShuffleT indices X64 All where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @Bool)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 Bool => BinaryShuffleT indices X64 All where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @Bool)
  {-# INLINE binaryShuffle #-}
newtype instance X64 Any = MkAnyX64 (X64 Bool)
instance PackX64 X64 Bool => PackX64 X64 Any where
  mkX64 = coerce (mkX64 @X64 @Bool)
  unpackX64 = coerce (unpackX64 @X64 @Bool)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 Bool => Broadcast X64 Any where
  broadcast = coerce (broadcast @X64 @Bool)
  {-# INLINE broadcast #-}
instance SelectableF X64 Bool => SelectableF X64 Any where
  selectF = coerce (selectF @X64 @Bool)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 Bool => UnaryShuffleT indices X64 Any where
  unaryShuffle = coerce (unaryShuffle @indices @X64 @Bool)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 Bool => BinaryShuffleT indices X64 Any where
  binaryShuffle = coerce (binaryShuffle @indices @X64 @Bool)
  {-# INLINE binaryShuffle #-}
instance (Num a, NumF X64 a) => Semigroup (X64 (Sum a)) where
  (<>) = coerce ((+) @(X64 a))
  {-# INLINE (<>) #-}
instance (Num a, NumF X64 a) => Monoid (X64 (Sum a)) where
  mempty = MkSumX64 (fromIntegerF 0)
  {-# INLINE mempty #-}
instance (Num a, NumF X64 a) => Semigroup (X64 (Product a)) where
  (<>) = coerce ((*) @(X64 a))
  {-# INLINE (<>) #-}
instance (Num a, NumF X64 a) => Monoid (X64 (Product a)) where
  mempty = MkProductX64 (fromIntegerF 1)
  {-# INLINE mempty #-}
instance (MinMax (X64 a), MinMaxIsCompatibleWithOrd a) => Semigroup (X64 (Min a)) where
  (<>) = coerce (min @(X64 a))
  {-# INLINE (<>) #-}
instance (Bounded a, MinMax (X64 a), MinMaxIsCompatibleWithOrd a, Broadcast X64 a) => Monoid (X64 (Min a)) where
  mempty = MkMinX64 (broadcast maxBound)
  {-# INLINE mempty #-}
instance (MinMax (X64 a), MinMaxIsCompatibleWithOrd a) => Semigroup (X64 (Max a)) where
  (<>) = coerce (max @(X64 a))
  {-# INLINE (<>) #-}
instance (Bounded a, MinMax (X64 a), MinMaxIsCompatibleWithOrd a, Broadcast X64 a) => Monoid (X64 (Max a)) where
  mempty = MkMaxX64 (broadcast minBound)
  {-# INLINE mempty #-}
instance MinMax (X64 a) => Semigroup (X64 (IEEEMin a)) where
  (<>) = coerce (min @(X64 a))
  {-# INLINE (<>) #-}
instance MinMax (X64 a) => Semigroup (X64 (IEEEMax a)) where
  (<>) = coerce (max @(X64 a))
  {-# INLINE (<>) #-}
instance MinMax (X64 a) => Semigroup (X64 (MinimumNumber a)) where
  (<>) = coerce (minimumNumber @(X64 a))
  {-# INLINE (<>) #-}
instance MinMax (X64 a) => Semigroup (X64 (MaximumNumber a)) where
  (<>) = coerce (maximumNumber @(X64 a))
  {-# INLINE (<>) #-}
instance Semigroup (X64 All) where
  (<>) = coerce ((B..&.) @(X64 Bool))
  {-# INLINE (<>) #-}
instance Monoid (X64 All) where
  mempty = MkAllX64 (broadcast True)
  {-# INLINE mempty #-}
instance Semigroup (X64 Any) where
  (<>) = coerce ((B..|.) @(X64 Bool))
  {-# INLINE (<>) #-}
instance Monoid (X64 Any) where
  mempty = MkAnyX64 (broadcast False)
  {-# INLINE mempty #-}
data instance X64 (Complex a) = MkComplexX64 !(X64 a) !(X64 a)
instance PackX64 X64 a => PackX64 X64 (Complex a) where
  mkX64 (x0 :+ y0) (x1 :+ y1) (x2 :+ y2) (x3 :+ y3) (x4 :+ y4) (x5 :+ y5) (x6 :+ y6) (x7 :+ y7) (x8 :+ y8) (x9 :+ y9) (x10 :+ y10) (x11 :+ y11) (x12 :+ y12) (x13 :+ y13) (x14 :+ y14) (x15 :+ y15) (x16 :+ y16) (x17 :+ y17) (x18 :+ y18) (x19 :+ y19) (x20 :+ y20) (x21 :+ y21) (x22 :+ y22) (x23 :+ y23) (x24 :+ y24) (x25 :+ y25) (x26 :+ y26) (x27 :+ y27) (x28 :+ y28) (x29 :+ y29) (x30 :+ y30) (x31 :+ y31) (x32 :+ y32) (x33 :+ y33) (x34 :+ y34) (x35 :+ y35) (x36 :+ y36) (x37 :+ y37) (x38 :+ y38) (x39 :+ y39) (x40 :+ y40) (x41 :+ y41) (x42 :+ y42) (x43 :+ y43) (x44 :+ y44) (x45 :+ y45) (x46 :+ y46) (x47 :+ y47) (x48 :+ y48) (x49 :+ y49) (x50 :+ y50) (x51 :+ y51) (x52 :+ y52) (x53 :+ y53) (x54 :+ y54) (x55 :+ y55) (x56 :+ y56) (x57 :+ y57) (x58 :+ y58) (x59 :+ y59) (x60 :+ y60) (x61 :+ y61) (x62 :+ y62) (x63 :+ y63) = MkComplexX64 (mkX64 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63) (mkX64 y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 y11 y12 y13 y14 y15 y16 y17 y18 y19 y20 y21 y22 y23 y24 y25 y26 y27 y28 y29 y30 y31 y32 y33 y34 y35 y36 y37 y38 y39 y40 y41 y42 y43 y44 y45 y46 y47 y48 y49 y50 y51 y52 y53 y54 y55 y56 y57 y58 y59 y60 y61 y62 y63)
  unpackX64 (MkComplexX64 s t) = case unpackX64 s of (x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31, x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47, x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63) -> case unpackX64 t of (y0, y1, y2, y3, y4, y5, y6, y7, y8, y9, y10, y11, y12, y13, y14, y15, y16, y17, y18, y19, y20, y21, y22, y23, y24, y25, y26, y27, y28, y29, y30, y31, y32, y33, y34, y35, y36, y37, y38, y39, y40, y41, y42, y43, y44, y45, y46, y47, y48, y49, y50, y51, y52, y53, y54, y55, y56, y57, y58, y59, y60, y61, y62, y63) -> (x0 :+ y0, x1 :+ y1, x2 :+ y2, x3 :+ y3, x4 :+ y4, x5 :+ y5, x6 :+ y6, x7 :+ y7, x8 :+ y8, x9 :+ y9, x10 :+ y10, x11 :+ y11, x12 :+ y12, x13 :+ y13, x14 :+ y14, x15 :+ y15, x16 :+ y16, x17 :+ y17, x18 :+ y18, x19 :+ y19, x20 :+ y20, x21 :+ y21, x22 :+ y22, x23 :+ y23, x24 :+ y24, x25 :+ y25, x26 :+ y26, x27 :+ y27, x28 :+ y28, x29 :+ y29, x30 :+ y30, x31 :+ y31, x32 :+ y32, x33 :+ y33, x34 :+ y34, x35 :+ y35, x36 :+ y36, x37 :+ y37, x38 :+ y38, x39 :+ y39, x40 :+ y40, x41 :+ y41, x42 :+ y42, x43 :+ y43, x44 :+ y44, x45 :+ y45, x46 :+ y46, x47 :+ y47, x48 :+ y48, x49 :+ y49, x50 :+ y50, x51 :+ y51, x52 :+ y52, x53 :+ y53, x54 :+ y54, x55 :+ y55, x56 :+ y56, x57 :+ y57, x58 :+ y58, x59 :+ y59, x60 :+ y60, x61 :+ y61, x62 :+ y62, x63 :+ y63)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 a => Broadcast X64 (Complex a) where
  broadcast (x :+ y) = MkComplexX64 (broadcast x) (broadcast y)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (Complex a) where
  selectF !cond (MkComplexX64 x y) (MkComplexX64 x' y') = MkComplexX64 (selectF cond x x') (selectF cond y y')
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X64 a => UnaryShuffleT indices X64 (Complex a) where
  unaryShuffle (MkComplexX64 x y) = MkComplexX64 (unaryShuffle @indices x) (unaryShuffle @indices y)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X64 a => BinaryShuffleT indices X64 (Complex a) where
  binaryShuffle (MkComplexX64 x y) (MkComplexX64 u v) = MkComplexX64 (binaryShuffle @indices x u) (binaryShuffle @indices y v)
  {-# INLINE binaryShuffle #-}
data instance X64 (Maybe a) = MkMaybeX64 !(X64 Bool) !(X64 a)
instance (Default a, PackX64 X64 a) => PackX64 X64 (Maybe a) where
  mkX64 x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 x18 x19 x20 x21 x22 x23 x24 x25 x26 x27 x28 x29 x30 x31 x32 x33 x34 x35 x36 x37 x38 x39 x40 x41 x42 x43 x44 x45 x46 x47 x48 x49 x50 x51 x52 x53 x54 x55 x56 x57 x58 x59 x60 x61 x62 x63 = MkMaybeX64 (mkX64 (isJust x0) (isJust x1) (isJust x2) (isJust x3) (isJust x4) (isJust x5) (isJust x6) (isJust x7) (isJust x8) (isJust x9) (isJust x10) (isJust x11) (isJust x12) (isJust x13) (isJust x14) (isJust x15) (isJust x16) (isJust x17) (isJust x18) (isJust x19) (isJust x20) (isJust x21) (isJust x22) (isJust x23) (isJust x24) (isJust x25) (isJust x26) (isJust x27) (isJust x28) (isJust x29) (isJust x30) (isJust x31) (isJust x32) (isJust x33) (isJust x34) (isJust x35) (isJust x36) (isJust x37) (isJust x38) (isJust x39) (isJust x40) (isJust x41) (isJust x42) (isJust x43) (isJust x44) (isJust x45) (isJust x46) (isJust x47) (isJust x48) (isJust x49) (isJust x50) (isJust x51) (isJust x52) (isJust x53) (isJust x54) (isJust x55) (isJust x56) (isJust x57) (isJust x58) (isJust x59) (isJust x60) (isJust x61) (isJust x62) (isJust x63)) (mkX64 (fromMaybe def x0) (fromMaybe def x1) (fromMaybe def x2) (fromMaybe def x3) (fromMaybe def x4) (fromMaybe def x5) (fromMaybe def x6) (fromMaybe def x7) (fromMaybe def x8) (fromMaybe def x9) (fromMaybe def x10) (fromMaybe def x11) (fromMaybe def x12) (fromMaybe def x13) (fromMaybe def x14) (fromMaybe def x15) (fromMaybe def x16) (fromMaybe def x17) (fromMaybe def x18) (fromMaybe def x19) (fromMaybe def x20) (fromMaybe def x21) (fromMaybe def x22) (fromMaybe def x23) (fromMaybe def x24) (fromMaybe def x25) (fromMaybe def x26) (fromMaybe def x27) (fromMaybe def x28) (fromMaybe def x29) (fromMaybe def x30) (fromMaybe def x31) (fromMaybe def x32) (fromMaybe def x33) (fromMaybe def x34) (fromMaybe def x35) (fromMaybe def x36) (fromMaybe def x37) (fromMaybe def x38) (fromMaybe def x39) (fromMaybe def x40) (fromMaybe def x41) (fromMaybe def x42) (fromMaybe def x43) (fromMaybe def x44) (fromMaybe def x45) (fromMaybe def x46) (fromMaybe def x47) (fromMaybe def x48) (fromMaybe def x49) (fromMaybe def x50) (fromMaybe def x51) (fromMaybe def x52) (fromMaybe def x53) (fromMaybe def x54) (fromMaybe def x55) (fromMaybe def x56) (fromMaybe def x57) (fromMaybe def x58) (fromMaybe def x59) (fromMaybe def x60) (fromMaybe def x61) (fromMaybe def x62) (fromMaybe def x63))
  unpackX64 (MkMaybeX64 x y) = case unpackX64 x of (x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31, x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47, x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63) -> case unpackX64 y of (y0, y1, y2, y3, y4, y5, y6, y7, y8, y9, y10, y11, y12, y13, y14, y15, y16, y17, y18, y19, y20, y21, y22, y23, y24, y25, y26, y27, y28, y29, y30, y31, y32, y33, y34, y35, y36, y37, y38, y39, y40, y41, y42, y43, y44, y45, y46, y47, y48, y49, y50, y51, y52, y53, y54, y55, y56, y57, y58, y59, y60, y61, y62, y63) -> (if x0 then Just y0 else Nothing, if x1 then Just y1 else Nothing, if x2 then Just y2 else Nothing, if x3 then Just y3 else Nothing, if x4 then Just y4 else Nothing, if x5 then Just y5 else Nothing, if x6 then Just y6 else Nothing, if x7 then Just y7 else Nothing, if x8 then Just y8 else Nothing, if x9 then Just y9 else Nothing, if x10 then Just y10 else Nothing, if x11 then Just y11 else Nothing, if x12 then Just y12 else Nothing, if x13 then Just y13 else Nothing, if x14 then Just y14 else Nothing, if x15 then Just y15 else Nothing, if x16 then Just y16 else Nothing, if x17 then Just y17 else Nothing, if x18 then Just y18 else Nothing, if x19 then Just y19 else Nothing, if x20 then Just y20 else Nothing, if x21 then Just y21 else Nothing, if x22 then Just y22 else Nothing, if x23 then Just y23 else Nothing, if x24 then Just y24 else Nothing, if x25 then Just y25 else Nothing, if x26 then Just y26 else Nothing, if x27 then Just y27 else Nothing, if x28 then Just y28 else Nothing, if x29 then Just y29 else Nothing, if x30 then Just y30 else Nothing, if x31 then Just y31 else Nothing, if x32 then Just y32 else Nothing, if x33 then Just y33 else Nothing, if x34 then Just y34 else Nothing, if x35 then Just y35 else Nothing, if x36 then Just y36 else Nothing, if x37 then Just y37 else Nothing, if x38 then Just y38 else Nothing, if x39 then Just y39 else Nothing, if x40 then Just y40 else Nothing, if x41 then Just y41 else Nothing, if x42 then Just y42 else Nothing, if x43 then Just y43 else Nothing, if x44 then Just y44 else Nothing, if x45 then Just y45 else Nothing, if x46 then Just y46 else Nothing, if x47 then Just y47 else Nothing, if x48 then Just y48 else Nothing, if x49 then Just y49 else Nothing, if x50 then Just y50 else Nothing, if x51 then Just y51 else Nothing, if x52 then Just y52 else Nothing, if x53 then Just y53 else Nothing, if x54 then Just y54 else Nothing, if x55 then Just y55 else Nothing, if x56 then Just y56 else Nothing, if x57 then Just y57 else Nothing, if x58 then Just y58 else Nothing, if x59 then Just y59 else Nothing, if x60 then Just y60 else Nothing, if x61 then Just y61 else Nothing, if x62 then Just y62 else Nothing, if x63 then Just y63 else Nothing)
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance (Default a, Broadcast X64 a) => Broadcast X64 (Maybe a) where
  broadcast (Just x) = MkMaybeX64 (broadcast True) (broadcast x)
  broadcast Nothing = MkMaybeX64 (broadcast False) (broadcast def)
  {-# INLINE broadcast #-}
instance SelectableF X64 a => SelectableF X64 (Maybe a) where
  selectF !cond (MkMaybeX64 x y) (MkMaybeX64 x' y') = MkMaybeX64 (selectF cond x x') (selectF cond y y')
  {-# INLINE selectF #-}
instance (UnaryShuffleT indices X64 Bool, UnaryShuffleT indices X64 a) => UnaryShuffleT indices X64 (Maybe a) where
  unaryShuffle (MkMaybeX64 x y) = MkMaybeX64 (unaryShuffle @indices x) (unaryShuffle @indices y)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X64 Bool, BinaryShuffleT indices X64 a) => BinaryShuffleT indices X64 (Maybe a) where
  binaryShuffle (MkMaybeX64 x y) (MkMaybeX64 u v) = MkMaybeX64 (binaryShuffle @indices x u) (binaryShuffle @indices y v)
  {-# INLINE binaryShuffle #-}
data instance X64 () = MkUnitX64
instance PackX64 X64 () where
  mkX64 _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ = MkUnitX64
  unpackX64 MkUnitX64 = ((), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), (), ())
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance Broadcast X64 () where
  broadcast _ = MkUnitX64
  {-# INLINE broadcast #-}
instance SelectableF X64 () where
  selectF _ _ _ = MkUnitX64
  {-# INLINE selectF #-}
instance EquatableF X64 () where
  eqF _ _ = broadcast True
  neF _ _ = broadcast False
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (i0 < 64, i1 < 64, i2 < 64, i3 < 64, i4 < 64, i5 < 64, i6 < 64, i7 < 64, i8 < 64, i9 < 64, i10 < 64, i11 < 64, i12 < 64, i13 < 64, i14 < 64, i15 < 64, i16 < 64, i17 < 64, i18 < 64, i19 < 64, i20 < 64, i21 < 64, i22 < 64, i23 < 64, i24 < 64, i25 < 64, i26 < 64, i27 < 64, i28 < 64, i29 < 64, i30 < 64, i31 < 64, i32 < 64, i33 < 64, i34 < 64, i35 < 64, i36 < 64, i37 < 64, i38 < 64, i39 < 64, i40 < 64, i41 < 64, i42 < 64, i43 < 64, i44 < 64, i45 < 64, i46 < 64, i47 < 64, i48 < 64, i49 < 64, i50 < 64, i51 < 64, i52 < 64, i53 < 64, i54 < 64, i55 < 64, i56 < 64, i57 < 64, i58 < 64, i59 < 64, i60 < 64, i61 < 64, i62 < 64, i63 < 64) => UnaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 () where
  unaryShuffle _ = MkUnitX64
  {-# INLINE unaryShuffle #-}
instance (i0 < 128, i1 < 128, i2 < 128, i3 < 128, i4 < 128, i5 < 128, i6 < 128, i7 < 128, i8 < 128, i9 < 128, i10 < 128, i11 < 128, i12 < 128, i13 < 128, i14 < 128, i15 < 128, i16 < 128, i17 < 128, i18 < 128, i19 < 128, i20 < 128, i21 < 128, i22 < 128, i23 < 128, i24 < 128, i25 < 128, i26 < 128, i27 < 128, i28 < 128, i29 < 128, i30 < 128, i31 < 128, i32 < 128, i33 < 128, i34 < 128, i35 < 128, i36 < 128, i37 < 128, i38 < 128, i39 < 128, i40 < 128, i41 < 128, i42 < 128, i43 < 128, i44 < 128, i45 < 128, i46 < 128, i47 < 128, i48 < 128, i49 < 128, i50 < 128, i51 < 128, i52 < 128, i53 < 128, i54 < 128, i55 < 128, i56 < 128, i57 < 128, i58 < 128, i59 < 128, i60 < 128, i61 < 128, i62 < 128, i63 < 128) => BinaryShuffleT '[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, i32, i33, i34, i35, i36, i37, i38, i39, i40, i41, i42, i43, i44, i45, i46, i47, i48, i49, i50, i51, i52, i53, i54, i55, i56, i57, i58, i59, i60, i61, i62, i63] X64 () where
  binaryShuffle _ _ = MkUnitX64
  {-# INLINE binaryShuffle #-}
instance Semigroup (X64()) where
  _ <> _ = MkUnitX64
  {-# INLINE (<>) #-}
instance Monoid (X64()) where
  mempty = MkUnitX64
  {-# INLINE mempty #-}
data instance X64 (a0, a1) = MkTuple2X64 !(X64 a0) !(X64 a1)
instance (PackX64 X64 a0, PackX64 X64 a1) => PackX64 X64 (a0, a1) where
  mkX64 (x0_0, x0_1) (x1_0, x1_1) (x2_0, x2_1) (x3_0, x3_1) (x4_0, x4_1) (x5_0, x5_1) (x6_0, x6_1) (x7_0, x7_1) (x8_0, x8_1) (x9_0, x9_1) (x10_0, x10_1) (x11_0, x11_1) (x12_0, x12_1) (x13_0, x13_1) (x14_0, x14_1) (x15_0, x15_1) (x16_0, x16_1) (x17_0, x17_1) (x18_0, x18_1) (x19_0, x19_1) (x20_0, x20_1) (x21_0, x21_1) (x22_0, x22_1) (x23_0, x23_1) (x24_0, x24_1) (x25_0, x25_1) (x26_0, x26_1) (x27_0, x27_1) (x28_0, x28_1) (x29_0, x29_1) (x30_0, x30_1) (x31_0, x31_1) (x32_0, x32_1) (x33_0, x33_1) (x34_0, x34_1) (x35_0, x35_1) (x36_0, x36_1) (x37_0, x37_1) (x38_0, x38_1) (x39_0, x39_1) (x40_0, x40_1) (x41_0, x41_1) (x42_0, x42_1) (x43_0, x43_1) (x44_0, x44_1) (x45_0, x45_1) (x46_0, x46_1) (x47_0, x47_1) (x48_0, x48_1) (x49_0, x49_1) (x50_0, x50_1) (x51_0, x51_1) (x52_0, x52_1) (x53_0, x53_1) (x54_0, x54_1) (x55_0, x55_1) (x56_0, x56_1) (x57_0, x57_1) (x58_0, x58_1) (x59_0, x59_1) (x60_0, x60_1) (x61_0, x61_1) (x62_0, x62_1) (x63_0, x63_1) = MkTuple2X64 (mkX64 x0_0 x1_0 x2_0 x3_0 x4_0 x5_0 x6_0 x7_0 x8_0 x9_0 x10_0 x11_0 x12_0 x13_0 x14_0 x15_0 x16_0 x17_0 x18_0 x19_0 x20_0 x21_0 x22_0 x23_0 x24_0 x25_0 x26_0 x27_0 x28_0 x29_0 x30_0 x31_0 x32_0 x33_0 x34_0 x35_0 x36_0 x37_0 x38_0 x39_0 x40_0 x41_0 x42_0 x43_0 x44_0 x45_0 x46_0 x47_0 x48_0 x49_0 x50_0 x51_0 x52_0 x53_0 x54_0 x55_0 x56_0 x57_0 x58_0 x59_0 x60_0 x61_0 x62_0 x63_0) (mkX64 x0_1 x1_1 x2_1 x3_1 x4_1 x5_1 x6_1 x7_1 x8_1 x9_1 x10_1 x11_1 x12_1 x13_1 x14_1 x15_1 x16_1 x17_1 x18_1 x19_1 x20_1 x21_1 x22_1 x23_1 x24_1 x25_1 x26_1 x27_1 x28_1 x29_1 x30_1 x31_1 x32_1 x33_1 x34_1 x35_1 x36_1 x37_1 x38_1 x39_1 x40_1 x41_1 x42_1 x43_1 x44_1 x45_1 x46_1 x47_1 x48_1 x49_1 x50_1 x51_1 x52_1 x53_1 x54_1 x55_1 x56_1 x57_1 x58_1 x59_1 x60_1 x61_1 x62_1 x63_1)
  unpackX64 (MkTuple2X64 v0 v1) = case unpackX64 v0 of (x0_0, x1_0, x2_0, x3_0, x4_0, x5_0, x6_0, x7_0, x8_0, x9_0, x10_0, x11_0, x12_0, x13_0, x14_0, x15_0, x16_0, x17_0, x18_0, x19_0, x20_0, x21_0, x22_0, x23_0, x24_0, x25_0, x26_0, x27_0, x28_0, x29_0, x30_0, x31_0, x32_0, x33_0, x34_0, x35_0, x36_0, x37_0, x38_0, x39_0, x40_0, x41_0, x42_0, x43_0, x44_0, x45_0, x46_0, x47_0, x48_0, x49_0, x50_0, x51_0, x52_0, x53_0, x54_0, x55_0, x56_0, x57_0, x58_0, x59_0, x60_0, x61_0, x62_0, x63_0) -> case unpackX64 v1 of (x0_1, x1_1, x2_1, x3_1, x4_1, x5_1, x6_1, x7_1, x8_1, x9_1, x10_1, x11_1, x12_1, x13_1, x14_1, x15_1, x16_1, x17_1, x18_1, x19_1, x20_1, x21_1, x22_1, x23_1, x24_1, x25_1, x26_1, x27_1, x28_1, x29_1, x30_1, x31_1, x32_1, x33_1, x34_1, x35_1, x36_1, x37_1, x38_1, x39_1, x40_1, x41_1, x42_1, x43_1, x44_1, x45_1, x46_1, x47_1, x48_1, x49_1, x50_1, x51_1, x52_1, x53_1, x54_1, x55_1, x56_1, x57_1, x58_1, x59_1, x60_1, x61_1, x62_1, x63_1) -> ((x0_0, x0_1), (x1_0, x1_1), (x2_0, x2_1), (x3_0, x3_1), (x4_0, x4_1), (x5_0, x5_1), (x6_0, x6_1), (x7_0, x7_1), (x8_0, x8_1), (x9_0, x9_1), (x10_0, x10_1), (x11_0, x11_1), (x12_0, x12_1), (x13_0, x13_1), (x14_0, x14_1), (x15_0, x15_1), (x16_0, x16_1), (x17_0, x17_1), (x18_0, x18_1), (x19_0, x19_1), (x20_0, x20_1), (x21_0, x21_1), (x22_0, x22_1), (x23_0, x23_1), (x24_0, x24_1), (x25_0, x25_1), (x26_0, x26_1), (x27_0, x27_1), (x28_0, x28_1), (x29_0, x29_1), (x30_0, x30_1), (x31_0, x31_1), (x32_0, x32_1), (x33_0, x33_1), (x34_0, x34_1), (x35_0, x35_1), (x36_0, x36_1), (x37_0, x37_1), (x38_0, x38_1), (x39_0, x39_1), (x40_0, x40_1), (x41_0, x41_1), (x42_0, x42_1), (x43_0, x43_1), (x44_0, x44_1), (x45_0, x45_1), (x46_0, x46_1), (x47_0, x47_1), (x48_0, x48_1), (x49_0, x49_1), (x50_0, x50_1), (x51_0, x51_1), (x52_0, x52_1), (x53_0, x53_1), (x54_0, x54_1), (x55_0, x55_1), (x56_0, x56_1), (x57_0, x57_1), (x58_0, x58_1), (x59_0, x59_1), (x60_0, x60_1), (x61_0, x61_1), (x62_0, x62_1), (x63_0, x63_1))
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance (Broadcast X64 a0, Broadcast X64 a1) => Broadcast X64 (a0, a1) where
  broadcast (x0, x1) = MkTuple2X64 (broadcast x0) (broadcast x1)
  {-# INLINE broadcast #-}
instance (SelectableF X64 a0, SelectableF X64 a1) => SelectableF X64 (a0, a1) where
  selectF !cond (MkTuple2X64 x0 x1) (MkTuple2X64 y0 y1) = MkTuple2X64 (selectF cond x0 y0) (selectF cond x1 y1)
  {-# INLINE selectF #-}
instance (EquatableF X64 a0, EquatableF X64 a1) => EquatableF X64 (a0, a1) where
  eqF (MkTuple2X64 x0 x1) (MkTuple2X64 y0 y1) = eqF x0 y0 B..&. eqF x1 y1
  neF (MkTuple2X64 x0 x1) (MkTuple2X64 y0 y1) = neF x0 y0 B..|. neF x1 y1
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X64 a0, UnaryShuffleT indices X64 a1) => UnaryShuffleT indices X64 (a0, a1) where
  unaryShuffle (MkTuple2X64 x0 x1) = MkTuple2X64 (unaryShuffle @indices x0) (unaryShuffle @indices x1)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X64 a0, BinaryShuffleT indices X64 a1) => BinaryShuffleT indices X64 (a0, a1) where
  binaryShuffle (MkTuple2X64 x0 x1) (MkTuple2X64 y0 y1) = MkTuple2X64 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X64 a0), Semigroup (X64 a1)) => Semigroup (X64 (a0, a1)) where
  MkTuple2X64 x0 x1 <> MkTuple2X64 y0 y1 = MkTuple2X64 (x0 <> y0) (x1 <> y1)
  {-# INLINE (<>) #-}
instance (Monoid (X64 a0), Monoid (X64 a1)) => Monoid (X64 (a0, a1)) where
  mempty = MkTuple2X64 mempty mempty
  {-# INLINE mempty #-}
data instance X64 (a0, a1, a2) = MkTuple3X64 !(X64 a0) !(X64 a1) !(X64 a2)
instance (PackX64 X64 a0, PackX64 X64 a1, PackX64 X64 a2) => PackX64 X64 (a0, a1, a2) where
  mkX64 (x0_0, x0_1, x0_2) (x1_0, x1_1, x1_2) (x2_0, x2_1, x2_2) (x3_0, x3_1, x3_2) (x4_0, x4_1, x4_2) (x5_0, x5_1, x5_2) (x6_0, x6_1, x6_2) (x7_0, x7_1, x7_2) (x8_0, x8_1, x8_2) (x9_0, x9_1, x9_2) (x10_0, x10_1, x10_2) (x11_0, x11_1, x11_2) (x12_0, x12_1, x12_2) (x13_0, x13_1, x13_2) (x14_0, x14_1, x14_2) (x15_0, x15_1, x15_2) (x16_0, x16_1, x16_2) (x17_0, x17_1, x17_2) (x18_0, x18_1, x18_2) (x19_0, x19_1, x19_2) (x20_0, x20_1, x20_2) (x21_0, x21_1, x21_2) (x22_0, x22_1, x22_2) (x23_0, x23_1, x23_2) (x24_0, x24_1, x24_2) (x25_0, x25_1, x25_2) (x26_0, x26_1, x26_2) (x27_0, x27_1, x27_2) (x28_0, x28_1, x28_2) (x29_0, x29_1, x29_2) (x30_0, x30_1, x30_2) (x31_0, x31_1, x31_2) (x32_0, x32_1, x32_2) (x33_0, x33_1, x33_2) (x34_0, x34_1, x34_2) (x35_0, x35_1, x35_2) (x36_0, x36_1, x36_2) (x37_0, x37_1, x37_2) (x38_0, x38_1, x38_2) (x39_0, x39_1, x39_2) (x40_0, x40_1, x40_2) (x41_0, x41_1, x41_2) (x42_0, x42_1, x42_2) (x43_0, x43_1, x43_2) (x44_0, x44_1, x44_2) (x45_0, x45_1, x45_2) (x46_0, x46_1, x46_2) (x47_0, x47_1, x47_2) (x48_0, x48_1, x48_2) (x49_0, x49_1, x49_2) (x50_0, x50_1, x50_2) (x51_0, x51_1, x51_2) (x52_0, x52_1, x52_2) (x53_0, x53_1, x53_2) (x54_0, x54_1, x54_2) (x55_0, x55_1, x55_2) (x56_0, x56_1, x56_2) (x57_0, x57_1, x57_2) (x58_0, x58_1, x58_2) (x59_0, x59_1, x59_2) (x60_0, x60_1, x60_2) (x61_0, x61_1, x61_2) (x62_0, x62_1, x62_2) (x63_0, x63_1, x63_2) = MkTuple3X64 (mkX64 x0_0 x1_0 x2_0 x3_0 x4_0 x5_0 x6_0 x7_0 x8_0 x9_0 x10_0 x11_0 x12_0 x13_0 x14_0 x15_0 x16_0 x17_0 x18_0 x19_0 x20_0 x21_0 x22_0 x23_0 x24_0 x25_0 x26_0 x27_0 x28_0 x29_0 x30_0 x31_0 x32_0 x33_0 x34_0 x35_0 x36_0 x37_0 x38_0 x39_0 x40_0 x41_0 x42_0 x43_0 x44_0 x45_0 x46_0 x47_0 x48_0 x49_0 x50_0 x51_0 x52_0 x53_0 x54_0 x55_0 x56_0 x57_0 x58_0 x59_0 x60_0 x61_0 x62_0 x63_0) (mkX64 x0_1 x1_1 x2_1 x3_1 x4_1 x5_1 x6_1 x7_1 x8_1 x9_1 x10_1 x11_1 x12_1 x13_1 x14_1 x15_1 x16_1 x17_1 x18_1 x19_1 x20_1 x21_1 x22_1 x23_1 x24_1 x25_1 x26_1 x27_1 x28_1 x29_1 x30_1 x31_1 x32_1 x33_1 x34_1 x35_1 x36_1 x37_1 x38_1 x39_1 x40_1 x41_1 x42_1 x43_1 x44_1 x45_1 x46_1 x47_1 x48_1 x49_1 x50_1 x51_1 x52_1 x53_1 x54_1 x55_1 x56_1 x57_1 x58_1 x59_1 x60_1 x61_1 x62_1 x63_1) (mkX64 x0_2 x1_2 x2_2 x3_2 x4_2 x5_2 x6_2 x7_2 x8_2 x9_2 x10_2 x11_2 x12_2 x13_2 x14_2 x15_2 x16_2 x17_2 x18_2 x19_2 x20_2 x21_2 x22_2 x23_2 x24_2 x25_2 x26_2 x27_2 x28_2 x29_2 x30_2 x31_2 x32_2 x33_2 x34_2 x35_2 x36_2 x37_2 x38_2 x39_2 x40_2 x41_2 x42_2 x43_2 x44_2 x45_2 x46_2 x47_2 x48_2 x49_2 x50_2 x51_2 x52_2 x53_2 x54_2 x55_2 x56_2 x57_2 x58_2 x59_2 x60_2 x61_2 x62_2 x63_2)
  unpackX64 (MkTuple3X64 v0 v1 v2) = case unpackX64 v0 of (x0_0, x1_0, x2_0, x3_0, x4_0, x5_0, x6_0, x7_0, x8_0, x9_0, x10_0, x11_0, x12_0, x13_0, x14_0, x15_0, x16_0, x17_0, x18_0, x19_0, x20_0, x21_0, x22_0, x23_0, x24_0, x25_0, x26_0, x27_0, x28_0, x29_0, x30_0, x31_0, x32_0, x33_0, x34_0, x35_0, x36_0, x37_0, x38_0, x39_0, x40_0, x41_0, x42_0, x43_0, x44_0, x45_0, x46_0, x47_0, x48_0, x49_0, x50_0, x51_0, x52_0, x53_0, x54_0, x55_0, x56_0, x57_0, x58_0, x59_0, x60_0, x61_0, x62_0, x63_0) -> case unpackX64 v1 of (x0_1, x1_1, x2_1, x3_1, x4_1, x5_1, x6_1, x7_1, x8_1, x9_1, x10_1, x11_1, x12_1, x13_1, x14_1, x15_1, x16_1, x17_1, x18_1, x19_1, x20_1, x21_1, x22_1, x23_1, x24_1, x25_1, x26_1, x27_1, x28_1, x29_1, x30_1, x31_1, x32_1, x33_1, x34_1, x35_1, x36_1, x37_1, x38_1, x39_1, x40_1, x41_1, x42_1, x43_1, x44_1, x45_1, x46_1, x47_1, x48_1, x49_1, x50_1, x51_1, x52_1, x53_1, x54_1, x55_1, x56_1, x57_1, x58_1, x59_1, x60_1, x61_1, x62_1, x63_1) -> case unpackX64 v2 of (x0_2, x1_2, x2_2, x3_2, x4_2, x5_2, x6_2, x7_2, x8_2, x9_2, x10_2, x11_2, x12_2, x13_2, x14_2, x15_2, x16_2, x17_2, x18_2, x19_2, x20_2, x21_2, x22_2, x23_2, x24_2, x25_2, x26_2, x27_2, x28_2, x29_2, x30_2, x31_2, x32_2, x33_2, x34_2, x35_2, x36_2, x37_2, x38_2, x39_2, x40_2, x41_2, x42_2, x43_2, x44_2, x45_2, x46_2, x47_2, x48_2, x49_2, x50_2, x51_2, x52_2, x53_2, x54_2, x55_2, x56_2, x57_2, x58_2, x59_2, x60_2, x61_2, x62_2, x63_2) -> ((x0_0, x0_1, x0_2), (x1_0, x1_1, x1_2), (x2_0, x2_1, x2_2), (x3_0, x3_1, x3_2), (x4_0, x4_1, x4_2), (x5_0, x5_1, x5_2), (x6_0, x6_1, x6_2), (x7_0, x7_1, x7_2), (x8_0, x8_1, x8_2), (x9_0, x9_1, x9_2), (x10_0, x10_1, x10_2), (x11_0, x11_1, x11_2), (x12_0, x12_1, x12_2), (x13_0, x13_1, x13_2), (x14_0, x14_1, x14_2), (x15_0, x15_1, x15_2), (x16_0, x16_1, x16_2), (x17_0, x17_1, x17_2), (x18_0, x18_1, x18_2), (x19_0, x19_1, x19_2), (x20_0, x20_1, x20_2), (x21_0, x21_1, x21_2), (x22_0, x22_1, x22_2), (x23_0, x23_1, x23_2), (x24_0, x24_1, x24_2), (x25_0, x25_1, x25_2), (x26_0, x26_1, x26_2), (x27_0, x27_1, x27_2), (x28_0, x28_1, x28_2), (x29_0, x29_1, x29_2), (x30_0, x30_1, x30_2), (x31_0, x31_1, x31_2), (x32_0, x32_1, x32_2), (x33_0, x33_1, x33_2), (x34_0, x34_1, x34_2), (x35_0, x35_1, x35_2), (x36_0, x36_1, x36_2), (x37_0, x37_1, x37_2), (x38_0, x38_1, x38_2), (x39_0, x39_1, x39_2), (x40_0, x40_1, x40_2), (x41_0, x41_1, x41_2), (x42_0, x42_1, x42_2), (x43_0, x43_1, x43_2), (x44_0, x44_1, x44_2), (x45_0, x45_1, x45_2), (x46_0, x46_1, x46_2), (x47_0, x47_1, x47_2), (x48_0, x48_1, x48_2), (x49_0, x49_1, x49_2), (x50_0, x50_1, x50_2), (x51_0, x51_1, x51_2), (x52_0, x52_1, x52_2), (x53_0, x53_1, x53_2), (x54_0, x54_1, x54_2), (x55_0, x55_1, x55_2), (x56_0, x56_1, x56_2), (x57_0, x57_1, x57_2), (x58_0, x58_1, x58_2), (x59_0, x59_1, x59_2), (x60_0, x60_1, x60_2), (x61_0, x61_1, x61_2), (x62_0, x62_1, x62_2), (x63_0, x63_1, x63_2))
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance (Broadcast X64 a0, Broadcast X64 a1, Broadcast X64 a2) => Broadcast X64 (a0, a1, a2) where
  broadcast (x0, x1, x2) = MkTuple3X64 (broadcast x0) (broadcast x1) (broadcast x2)
  {-# INLINE broadcast #-}
instance (SelectableF X64 a0, SelectableF X64 a1, SelectableF X64 a2) => SelectableF X64 (a0, a1, a2) where
  selectF !cond (MkTuple3X64 x0 x1 x2) (MkTuple3X64 y0 y1 y2) = MkTuple3X64 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2)
  {-# INLINE selectF #-}
instance (EquatableF X64 a0, EquatableF X64 a1, EquatableF X64 a2) => EquatableF X64 (a0, a1, a2) where
  eqF (MkTuple3X64 x0 x1 x2) (MkTuple3X64 y0 y1 y2) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2
  neF (MkTuple3X64 x0 x1 x2) (MkTuple3X64 y0 y1 y2) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X64 a0, UnaryShuffleT indices X64 a1, UnaryShuffleT indices X64 a2) => UnaryShuffleT indices X64 (a0, a1, a2) where
  unaryShuffle (MkTuple3X64 x0 x1 x2) = MkTuple3X64 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X64 a0, BinaryShuffleT indices X64 a1, BinaryShuffleT indices X64 a2) => BinaryShuffleT indices X64 (a0, a1, a2) where
  binaryShuffle (MkTuple3X64 x0 x1 x2) (MkTuple3X64 y0 y1 y2) = MkTuple3X64 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X64 a0), Semigroup (X64 a1), Semigroup (X64 a2)) => Semigroup (X64 (a0, a1, a2)) where
  MkTuple3X64 x0 x1 x2 <> MkTuple3X64 y0 y1 y2 = MkTuple3X64 (x0 <> y0) (x1 <> y1) (x2 <> y2)
  {-# INLINE (<>) #-}
instance (Monoid (X64 a0), Monoid (X64 a1), Monoid (X64 a2)) => Monoid (X64 (a0, a1, a2)) where
  mempty = MkTuple3X64 mempty mempty mempty
  {-# INLINE mempty #-}
data instance X64 (a0, a1, a2, a3) = MkTuple4X64 !(X64 a0) !(X64 a1) !(X64 a2) !(X64 a3)
instance (PackX64 X64 a0, PackX64 X64 a1, PackX64 X64 a2, PackX64 X64 a3) => PackX64 X64 (a0, a1, a2, a3) where
  mkX64 (x0_0, x0_1, x0_2, x0_3) (x1_0, x1_1, x1_2, x1_3) (x2_0, x2_1, x2_2, x2_3) (x3_0, x3_1, x3_2, x3_3) (x4_0, x4_1, x4_2, x4_3) (x5_0, x5_1, x5_2, x5_3) (x6_0, x6_1, x6_2, x6_3) (x7_0, x7_1, x7_2, x7_3) (x8_0, x8_1, x8_2, x8_3) (x9_0, x9_1, x9_2, x9_3) (x10_0, x10_1, x10_2, x10_3) (x11_0, x11_1, x11_2, x11_3) (x12_0, x12_1, x12_2, x12_3) (x13_0, x13_1, x13_2, x13_3) (x14_0, x14_1, x14_2, x14_3) (x15_0, x15_1, x15_2, x15_3) (x16_0, x16_1, x16_2, x16_3) (x17_0, x17_1, x17_2, x17_3) (x18_0, x18_1, x18_2, x18_3) (x19_0, x19_1, x19_2, x19_3) (x20_0, x20_1, x20_2, x20_3) (x21_0, x21_1, x21_2, x21_3) (x22_0, x22_1, x22_2, x22_3) (x23_0, x23_1, x23_2, x23_3) (x24_0, x24_1, x24_2, x24_3) (x25_0, x25_1, x25_2, x25_3) (x26_0, x26_1, x26_2, x26_3) (x27_0, x27_1, x27_2, x27_3) (x28_0, x28_1, x28_2, x28_3) (x29_0, x29_1, x29_2, x29_3) (x30_0, x30_1, x30_2, x30_3) (x31_0, x31_1, x31_2, x31_3) (x32_0, x32_1, x32_2, x32_3) (x33_0, x33_1, x33_2, x33_3) (x34_0, x34_1, x34_2, x34_3) (x35_0, x35_1, x35_2, x35_3) (x36_0, x36_1, x36_2, x36_3) (x37_0, x37_1, x37_2, x37_3) (x38_0, x38_1, x38_2, x38_3) (x39_0, x39_1, x39_2, x39_3) (x40_0, x40_1, x40_2, x40_3) (x41_0, x41_1, x41_2, x41_3) (x42_0, x42_1, x42_2, x42_3) (x43_0, x43_1, x43_2, x43_3) (x44_0, x44_1, x44_2, x44_3) (x45_0, x45_1, x45_2, x45_3) (x46_0, x46_1, x46_2, x46_3) (x47_0, x47_1, x47_2, x47_3) (x48_0, x48_1, x48_2, x48_3) (x49_0, x49_1, x49_2, x49_3) (x50_0, x50_1, x50_2, x50_3) (x51_0, x51_1, x51_2, x51_3) (x52_0, x52_1, x52_2, x52_3) (x53_0, x53_1, x53_2, x53_3) (x54_0, x54_1, x54_2, x54_3) (x55_0, x55_1, x55_2, x55_3) (x56_0, x56_1, x56_2, x56_3) (x57_0, x57_1, x57_2, x57_3) (x58_0, x58_1, x58_2, x58_3) (x59_0, x59_1, x59_2, x59_3) (x60_0, x60_1, x60_2, x60_3) (x61_0, x61_1, x61_2, x61_3) (x62_0, x62_1, x62_2, x62_3) (x63_0, x63_1, x63_2, x63_3) = MkTuple4X64 (mkX64 x0_0 x1_0 x2_0 x3_0 x4_0 x5_0 x6_0 x7_0 x8_0 x9_0 x10_0 x11_0 x12_0 x13_0 x14_0 x15_0 x16_0 x17_0 x18_0 x19_0 x20_0 x21_0 x22_0 x23_0 x24_0 x25_0 x26_0 x27_0 x28_0 x29_0 x30_0 x31_0 x32_0 x33_0 x34_0 x35_0 x36_0 x37_0 x38_0 x39_0 x40_0 x41_0 x42_0 x43_0 x44_0 x45_0 x46_0 x47_0 x48_0 x49_0 x50_0 x51_0 x52_0 x53_0 x54_0 x55_0 x56_0 x57_0 x58_0 x59_0 x60_0 x61_0 x62_0 x63_0) (mkX64 x0_1 x1_1 x2_1 x3_1 x4_1 x5_1 x6_1 x7_1 x8_1 x9_1 x10_1 x11_1 x12_1 x13_1 x14_1 x15_1 x16_1 x17_1 x18_1 x19_1 x20_1 x21_1 x22_1 x23_1 x24_1 x25_1 x26_1 x27_1 x28_1 x29_1 x30_1 x31_1 x32_1 x33_1 x34_1 x35_1 x36_1 x37_1 x38_1 x39_1 x40_1 x41_1 x42_1 x43_1 x44_1 x45_1 x46_1 x47_1 x48_1 x49_1 x50_1 x51_1 x52_1 x53_1 x54_1 x55_1 x56_1 x57_1 x58_1 x59_1 x60_1 x61_1 x62_1 x63_1) (mkX64 x0_2 x1_2 x2_2 x3_2 x4_2 x5_2 x6_2 x7_2 x8_2 x9_2 x10_2 x11_2 x12_2 x13_2 x14_2 x15_2 x16_2 x17_2 x18_2 x19_2 x20_2 x21_2 x22_2 x23_2 x24_2 x25_2 x26_2 x27_2 x28_2 x29_2 x30_2 x31_2 x32_2 x33_2 x34_2 x35_2 x36_2 x37_2 x38_2 x39_2 x40_2 x41_2 x42_2 x43_2 x44_2 x45_2 x46_2 x47_2 x48_2 x49_2 x50_2 x51_2 x52_2 x53_2 x54_2 x55_2 x56_2 x57_2 x58_2 x59_2 x60_2 x61_2 x62_2 x63_2) (mkX64 x0_3 x1_3 x2_3 x3_3 x4_3 x5_3 x6_3 x7_3 x8_3 x9_3 x10_3 x11_3 x12_3 x13_3 x14_3 x15_3 x16_3 x17_3 x18_3 x19_3 x20_3 x21_3 x22_3 x23_3 x24_3 x25_3 x26_3 x27_3 x28_3 x29_3 x30_3 x31_3 x32_3 x33_3 x34_3 x35_3 x36_3 x37_3 x38_3 x39_3 x40_3 x41_3 x42_3 x43_3 x44_3 x45_3 x46_3 x47_3 x48_3 x49_3 x50_3 x51_3 x52_3 x53_3 x54_3 x55_3 x56_3 x57_3 x58_3 x59_3 x60_3 x61_3 x62_3 x63_3)
  unpackX64 (MkTuple4X64 v0 v1 v2 v3) = case unpackX64 v0 of (x0_0, x1_0, x2_0, x3_0, x4_0, x5_0, x6_0, x7_0, x8_0, x9_0, x10_0, x11_0, x12_0, x13_0, x14_0, x15_0, x16_0, x17_0, x18_0, x19_0, x20_0, x21_0, x22_0, x23_0, x24_0, x25_0, x26_0, x27_0, x28_0, x29_0, x30_0, x31_0, x32_0, x33_0, x34_0, x35_0, x36_0, x37_0, x38_0, x39_0, x40_0, x41_0, x42_0, x43_0, x44_0, x45_0, x46_0, x47_0, x48_0, x49_0, x50_0, x51_0, x52_0, x53_0, x54_0, x55_0, x56_0, x57_0, x58_0, x59_0, x60_0, x61_0, x62_0, x63_0) -> case unpackX64 v1 of (x0_1, x1_1, x2_1, x3_1, x4_1, x5_1, x6_1, x7_1, x8_1, x9_1, x10_1, x11_1, x12_1, x13_1, x14_1, x15_1, x16_1, x17_1, x18_1, x19_1, x20_1, x21_1, x22_1, x23_1, x24_1, x25_1, x26_1, x27_1, x28_1, x29_1, x30_1, x31_1, x32_1, x33_1, x34_1, x35_1, x36_1, x37_1, x38_1, x39_1, x40_1, x41_1, x42_1, x43_1, x44_1, x45_1, x46_1, x47_1, x48_1, x49_1, x50_1, x51_1, x52_1, x53_1, x54_1, x55_1, x56_1, x57_1, x58_1, x59_1, x60_1, x61_1, x62_1, x63_1) -> case unpackX64 v2 of (x0_2, x1_2, x2_2, x3_2, x4_2, x5_2, x6_2, x7_2, x8_2, x9_2, x10_2, x11_2, x12_2, x13_2, x14_2, x15_2, x16_2, x17_2, x18_2, x19_2, x20_2, x21_2, x22_2, x23_2, x24_2, x25_2, x26_2, x27_2, x28_2, x29_2, x30_2, x31_2, x32_2, x33_2, x34_2, x35_2, x36_2, x37_2, x38_2, x39_2, x40_2, x41_2, x42_2, x43_2, x44_2, x45_2, x46_2, x47_2, x48_2, x49_2, x50_2, x51_2, x52_2, x53_2, x54_2, x55_2, x56_2, x57_2, x58_2, x59_2, x60_2, x61_2, x62_2, x63_2) -> case unpackX64 v3 of (x0_3, x1_3, x2_3, x3_3, x4_3, x5_3, x6_3, x7_3, x8_3, x9_3, x10_3, x11_3, x12_3, x13_3, x14_3, x15_3, x16_3, x17_3, x18_3, x19_3, x20_3, x21_3, x22_3, x23_3, x24_3, x25_3, x26_3, x27_3, x28_3, x29_3, x30_3, x31_3, x32_3, x33_3, x34_3, x35_3, x36_3, x37_3, x38_3, x39_3, x40_3, x41_3, x42_3, x43_3, x44_3, x45_3, x46_3, x47_3, x48_3, x49_3, x50_3, x51_3, x52_3, x53_3, x54_3, x55_3, x56_3, x57_3, x58_3, x59_3, x60_3, x61_3, x62_3, x63_3) -> ((x0_0, x0_1, x0_2, x0_3), (x1_0, x1_1, x1_2, x1_3), (x2_0, x2_1, x2_2, x2_3), (x3_0, x3_1, x3_2, x3_3), (x4_0, x4_1, x4_2, x4_3), (x5_0, x5_1, x5_2, x5_3), (x6_0, x6_1, x6_2, x6_3), (x7_0, x7_1, x7_2, x7_3), (x8_0, x8_1, x8_2, x8_3), (x9_0, x9_1, x9_2, x9_3), (x10_0, x10_1, x10_2, x10_3), (x11_0, x11_1, x11_2, x11_3), (x12_0, x12_1, x12_2, x12_3), (x13_0, x13_1, x13_2, x13_3), (x14_0, x14_1, x14_2, x14_3), (x15_0, x15_1, x15_2, x15_3), (x16_0, x16_1, x16_2, x16_3), (x17_0, x17_1, x17_2, x17_3), (x18_0, x18_1, x18_2, x18_3), (x19_0, x19_1, x19_2, x19_3), (x20_0, x20_1, x20_2, x20_3), (x21_0, x21_1, x21_2, x21_3), (x22_0, x22_1, x22_2, x22_3), (x23_0, x23_1, x23_2, x23_3), (x24_0, x24_1, x24_2, x24_3), (x25_0, x25_1, x25_2, x25_3), (x26_0, x26_1, x26_2, x26_3), (x27_0, x27_1, x27_2, x27_3), (x28_0, x28_1, x28_2, x28_3), (x29_0, x29_1, x29_2, x29_3), (x30_0, x30_1, x30_2, x30_3), (x31_0, x31_1, x31_2, x31_3), (x32_0, x32_1, x32_2, x32_3), (x33_0, x33_1, x33_2, x33_3), (x34_0, x34_1, x34_2, x34_3), (x35_0, x35_1, x35_2, x35_3), (x36_0, x36_1, x36_2, x36_3), (x37_0, x37_1, x37_2, x37_3), (x38_0, x38_1, x38_2, x38_3), (x39_0, x39_1, x39_2, x39_3), (x40_0, x40_1, x40_2, x40_3), (x41_0, x41_1, x41_2, x41_3), (x42_0, x42_1, x42_2, x42_3), (x43_0, x43_1, x43_2, x43_3), (x44_0, x44_1, x44_2, x44_3), (x45_0, x45_1, x45_2, x45_3), (x46_0, x46_1, x46_2, x46_3), (x47_0, x47_1, x47_2, x47_3), (x48_0, x48_1, x48_2, x48_3), (x49_0, x49_1, x49_2, x49_3), (x50_0, x50_1, x50_2, x50_3), (x51_0, x51_1, x51_2, x51_3), (x52_0, x52_1, x52_2, x52_3), (x53_0, x53_1, x53_2, x53_3), (x54_0, x54_1, x54_2, x54_3), (x55_0, x55_1, x55_2, x55_3), (x56_0, x56_1, x56_2, x56_3), (x57_0, x57_1, x57_2, x57_3), (x58_0, x58_1, x58_2, x58_3), (x59_0, x59_1, x59_2, x59_3), (x60_0, x60_1, x60_2, x60_3), (x61_0, x61_1, x61_2, x61_3), (x62_0, x62_1, x62_2, x62_3), (x63_0, x63_1, x63_2, x63_3))
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance (Broadcast X64 a0, Broadcast X64 a1, Broadcast X64 a2, Broadcast X64 a3) => Broadcast X64 (a0, a1, a2, a3) where
  broadcast (x0, x1, x2, x3) = MkTuple4X64 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3)
  {-# INLINE broadcast #-}
instance (SelectableF X64 a0, SelectableF X64 a1, SelectableF X64 a2, SelectableF X64 a3) => SelectableF X64 (a0, a1, a2, a3) where
  selectF !cond (MkTuple4X64 x0 x1 x2 x3) (MkTuple4X64 y0 y1 y2 y3) = MkTuple4X64 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3)
  {-# INLINE selectF #-}
instance (EquatableF X64 a0, EquatableF X64 a1, EquatableF X64 a2, EquatableF X64 a3) => EquatableF X64 (a0, a1, a2, a3) where
  eqF (MkTuple4X64 x0 x1 x2 x3) (MkTuple4X64 y0 y1 y2 y3) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3
  neF (MkTuple4X64 x0 x1 x2 x3) (MkTuple4X64 y0 y1 y2 y3) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X64 a0, UnaryShuffleT indices X64 a1, UnaryShuffleT indices X64 a2, UnaryShuffleT indices X64 a3) => UnaryShuffleT indices X64 (a0, a1, a2, a3) where
  unaryShuffle (MkTuple4X64 x0 x1 x2 x3) = MkTuple4X64 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X64 a0, BinaryShuffleT indices X64 a1, BinaryShuffleT indices X64 a2, BinaryShuffleT indices X64 a3) => BinaryShuffleT indices X64 (a0, a1, a2, a3) where
  binaryShuffle (MkTuple4X64 x0 x1 x2 x3) (MkTuple4X64 y0 y1 y2 y3) = MkTuple4X64 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X64 a0), Semigroup (X64 a1), Semigroup (X64 a2), Semigroup (X64 a3)) => Semigroup (X64 (a0, a1, a2, a3)) where
  MkTuple4X64 x0 x1 x2 x3 <> MkTuple4X64 y0 y1 y2 y3 = MkTuple4X64 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3)
  {-# INLINE (<>) #-}
instance (Monoid (X64 a0), Monoid (X64 a1), Monoid (X64 a2), Monoid (X64 a3)) => Monoid (X64 (a0, a1, a2, a3)) where
  mempty = MkTuple4X64 mempty mempty mempty mempty
  {-# INLINE mempty #-}
data instance X64 (a0, a1, a2, a3, a4) = MkTuple5X64 !(X64 a0) !(X64 a1) !(X64 a2) !(X64 a3) !(X64 a4)
instance (PackX64 X64 a0, PackX64 X64 a1, PackX64 X64 a2, PackX64 X64 a3, PackX64 X64 a4) => PackX64 X64 (a0, a1, a2, a3, a4) where
  mkX64 (x0_0, x0_1, x0_2, x0_3, x0_4) (x1_0, x1_1, x1_2, x1_3, x1_4) (x2_0, x2_1, x2_2, x2_3, x2_4) (x3_0, x3_1, x3_2, x3_3, x3_4) (x4_0, x4_1, x4_2, x4_3, x4_4) (x5_0, x5_1, x5_2, x5_3, x5_4) (x6_0, x6_1, x6_2, x6_3, x6_4) (x7_0, x7_1, x7_2, x7_3, x7_4) (x8_0, x8_1, x8_2, x8_3, x8_4) (x9_0, x9_1, x9_2, x9_3, x9_4) (x10_0, x10_1, x10_2, x10_3, x10_4) (x11_0, x11_1, x11_2, x11_3, x11_4) (x12_0, x12_1, x12_2, x12_3, x12_4) (x13_0, x13_1, x13_2, x13_3, x13_4) (x14_0, x14_1, x14_2, x14_3, x14_4) (x15_0, x15_1, x15_2, x15_3, x15_4) (x16_0, x16_1, x16_2, x16_3, x16_4) (x17_0, x17_1, x17_2, x17_3, x17_4) (x18_0, x18_1, x18_2, x18_3, x18_4) (x19_0, x19_1, x19_2, x19_3, x19_4) (x20_0, x20_1, x20_2, x20_3, x20_4) (x21_0, x21_1, x21_2, x21_3, x21_4) (x22_0, x22_1, x22_2, x22_3, x22_4) (x23_0, x23_1, x23_2, x23_3, x23_4) (x24_0, x24_1, x24_2, x24_3, x24_4) (x25_0, x25_1, x25_2, x25_3, x25_4) (x26_0, x26_1, x26_2, x26_3, x26_4) (x27_0, x27_1, x27_2, x27_3, x27_4) (x28_0, x28_1, x28_2, x28_3, x28_4) (x29_0, x29_1, x29_2, x29_3, x29_4) (x30_0, x30_1, x30_2, x30_3, x30_4) (x31_0, x31_1, x31_2, x31_3, x31_4) (x32_0, x32_1, x32_2, x32_3, x32_4) (x33_0, x33_1, x33_2, x33_3, x33_4) (x34_0, x34_1, x34_2, x34_3, x34_4) (x35_0, x35_1, x35_2, x35_3, x35_4) (x36_0, x36_1, x36_2, x36_3, x36_4) (x37_0, x37_1, x37_2, x37_3, x37_4) (x38_0, x38_1, x38_2, x38_3, x38_4) (x39_0, x39_1, x39_2, x39_3, x39_4) (x40_0, x40_1, x40_2, x40_3, x40_4) (x41_0, x41_1, x41_2, x41_3, x41_4) (x42_0, x42_1, x42_2, x42_3, x42_4) (x43_0, x43_1, x43_2, x43_3, x43_4) (x44_0, x44_1, x44_2, x44_3, x44_4) (x45_0, x45_1, x45_2, x45_3, x45_4) (x46_0, x46_1, x46_2, x46_3, x46_4) (x47_0, x47_1, x47_2, x47_3, x47_4) (x48_0, x48_1, x48_2, x48_3, x48_4) (x49_0, x49_1, x49_2, x49_3, x49_4) (x50_0, x50_1, x50_2, x50_3, x50_4) (x51_0, x51_1, x51_2, x51_3, x51_4) (x52_0, x52_1, x52_2, x52_3, x52_4) (x53_0, x53_1, x53_2, x53_3, x53_4) (x54_0, x54_1, x54_2, x54_3, x54_4) (x55_0, x55_1, x55_2, x55_3, x55_4) (x56_0, x56_1, x56_2, x56_3, x56_4) (x57_0, x57_1, x57_2, x57_3, x57_4) (x58_0, x58_1, x58_2, x58_3, x58_4) (x59_0, x59_1, x59_2, x59_3, x59_4) (x60_0, x60_1, x60_2, x60_3, x60_4) (x61_0, x61_1, x61_2, x61_3, x61_4) (x62_0, x62_1, x62_2, x62_3, x62_4) (x63_0, x63_1, x63_2, x63_3, x63_4) = MkTuple5X64 (mkX64 x0_0 x1_0 x2_0 x3_0 x4_0 x5_0 x6_0 x7_0 x8_0 x9_0 x10_0 x11_0 x12_0 x13_0 x14_0 x15_0 x16_0 x17_0 x18_0 x19_0 x20_0 x21_0 x22_0 x23_0 x24_0 x25_0 x26_0 x27_0 x28_0 x29_0 x30_0 x31_0 x32_0 x33_0 x34_0 x35_0 x36_0 x37_0 x38_0 x39_0 x40_0 x41_0 x42_0 x43_0 x44_0 x45_0 x46_0 x47_0 x48_0 x49_0 x50_0 x51_0 x52_0 x53_0 x54_0 x55_0 x56_0 x57_0 x58_0 x59_0 x60_0 x61_0 x62_0 x63_0) (mkX64 x0_1 x1_1 x2_1 x3_1 x4_1 x5_1 x6_1 x7_1 x8_1 x9_1 x10_1 x11_1 x12_1 x13_1 x14_1 x15_1 x16_1 x17_1 x18_1 x19_1 x20_1 x21_1 x22_1 x23_1 x24_1 x25_1 x26_1 x27_1 x28_1 x29_1 x30_1 x31_1 x32_1 x33_1 x34_1 x35_1 x36_1 x37_1 x38_1 x39_1 x40_1 x41_1 x42_1 x43_1 x44_1 x45_1 x46_1 x47_1 x48_1 x49_1 x50_1 x51_1 x52_1 x53_1 x54_1 x55_1 x56_1 x57_1 x58_1 x59_1 x60_1 x61_1 x62_1 x63_1) (mkX64 x0_2 x1_2 x2_2 x3_2 x4_2 x5_2 x6_2 x7_2 x8_2 x9_2 x10_2 x11_2 x12_2 x13_2 x14_2 x15_2 x16_2 x17_2 x18_2 x19_2 x20_2 x21_2 x22_2 x23_2 x24_2 x25_2 x26_2 x27_2 x28_2 x29_2 x30_2 x31_2 x32_2 x33_2 x34_2 x35_2 x36_2 x37_2 x38_2 x39_2 x40_2 x41_2 x42_2 x43_2 x44_2 x45_2 x46_2 x47_2 x48_2 x49_2 x50_2 x51_2 x52_2 x53_2 x54_2 x55_2 x56_2 x57_2 x58_2 x59_2 x60_2 x61_2 x62_2 x63_2) (mkX64 x0_3 x1_3 x2_3 x3_3 x4_3 x5_3 x6_3 x7_3 x8_3 x9_3 x10_3 x11_3 x12_3 x13_3 x14_3 x15_3 x16_3 x17_3 x18_3 x19_3 x20_3 x21_3 x22_3 x23_3 x24_3 x25_3 x26_3 x27_3 x28_3 x29_3 x30_3 x31_3 x32_3 x33_3 x34_3 x35_3 x36_3 x37_3 x38_3 x39_3 x40_3 x41_3 x42_3 x43_3 x44_3 x45_3 x46_3 x47_3 x48_3 x49_3 x50_3 x51_3 x52_3 x53_3 x54_3 x55_3 x56_3 x57_3 x58_3 x59_3 x60_3 x61_3 x62_3 x63_3) (mkX64 x0_4 x1_4 x2_4 x3_4 x4_4 x5_4 x6_4 x7_4 x8_4 x9_4 x10_4 x11_4 x12_4 x13_4 x14_4 x15_4 x16_4 x17_4 x18_4 x19_4 x20_4 x21_4 x22_4 x23_4 x24_4 x25_4 x26_4 x27_4 x28_4 x29_4 x30_4 x31_4 x32_4 x33_4 x34_4 x35_4 x36_4 x37_4 x38_4 x39_4 x40_4 x41_4 x42_4 x43_4 x44_4 x45_4 x46_4 x47_4 x48_4 x49_4 x50_4 x51_4 x52_4 x53_4 x54_4 x55_4 x56_4 x57_4 x58_4 x59_4 x60_4 x61_4 x62_4 x63_4)
  unpackX64 (MkTuple5X64 v0 v1 v2 v3 v4) = case unpackX64 v0 of (x0_0, x1_0, x2_0, x3_0, x4_0, x5_0, x6_0, x7_0, x8_0, x9_0, x10_0, x11_0, x12_0, x13_0, x14_0, x15_0, x16_0, x17_0, x18_0, x19_0, x20_0, x21_0, x22_0, x23_0, x24_0, x25_0, x26_0, x27_0, x28_0, x29_0, x30_0, x31_0, x32_0, x33_0, x34_0, x35_0, x36_0, x37_0, x38_0, x39_0, x40_0, x41_0, x42_0, x43_0, x44_0, x45_0, x46_0, x47_0, x48_0, x49_0, x50_0, x51_0, x52_0, x53_0, x54_0, x55_0, x56_0, x57_0, x58_0, x59_0, x60_0, x61_0, x62_0, x63_0) -> case unpackX64 v1 of (x0_1, x1_1, x2_1, x3_1, x4_1, x5_1, x6_1, x7_1, x8_1, x9_1, x10_1, x11_1, x12_1, x13_1, x14_1, x15_1, x16_1, x17_1, x18_1, x19_1, x20_1, x21_1, x22_1, x23_1, x24_1, x25_1, x26_1, x27_1, x28_1, x29_1, x30_1, x31_1, x32_1, x33_1, x34_1, x35_1, x36_1, x37_1, x38_1, x39_1, x40_1, x41_1, x42_1, x43_1, x44_1, x45_1, x46_1, x47_1, x48_1, x49_1, x50_1, x51_1, x52_1, x53_1, x54_1, x55_1, x56_1, x57_1, x58_1, x59_1, x60_1, x61_1, x62_1, x63_1) -> case unpackX64 v2 of (x0_2, x1_2, x2_2, x3_2, x4_2, x5_2, x6_2, x7_2, x8_2, x9_2, x10_2, x11_2, x12_2, x13_2, x14_2, x15_2, x16_2, x17_2, x18_2, x19_2, x20_2, x21_2, x22_2, x23_2, x24_2, x25_2, x26_2, x27_2, x28_2, x29_2, x30_2, x31_2, x32_2, x33_2, x34_2, x35_2, x36_2, x37_2, x38_2, x39_2, x40_2, x41_2, x42_2, x43_2, x44_2, x45_2, x46_2, x47_2, x48_2, x49_2, x50_2, x51_2, x52_2, x53_2, x54_2, x55_2, x56_2, x57_2, x58_2, x59_2, x60_2, x61_2, x62_2, x63_2) -> case unpackX64 v3 of (x0_3, x1_3, x2_3, x3_3, x4_3, x5_3, x6_3, x7_3, x8_3, x9_3, x10_3, x11_3, x12_3, x13_3, x14_3, x15_3, x16_3, x17_3, x18_3, x19_3, x20_3, x21_3, x22_3, x23_3, x24_3, x25_3, x26_3, x27_3, x28_3, x29_3, x30_3, x31_3, x32_3, x33_3, x34_3, x35_3, x36_3, x37_3, x38_3, x39_3, x40_3, x41_3, x42_3, x43_3, x44_3, x45_3, x46_3, x47_3, x48_3, x49_3, x50_3, x51_3, x52_3, x53_3, x54_3, x55_3, x56_3, x57_3, x58_3, x59_3, x60_3, x61_3, x62_3, x63_3) -> case unpackX64 v4 of (x0_4, x1_4, x2_4, x3_4, x4_4, x5_4, x6_4, x7_4, x8_4, x9_4, x10_4, x11_4, x12_4, x13_4, x14_4, x15_4, x16_4, x17_4, x18_4, x19_4, x20_4, x21_4, x22_4, x23_4, x24_4, x25_4, x26_4, x27_4, x28_4, x29_4, x30_4, x31_4, x32_4, x33_4, x34_4, x35_4, x36_4, x37_4, x38_4, x39_4, x40_4, x41_4, x42_4, x43_4, x44_4, x45_4, x46_4, x47_4, x48_4, x49_4, x50_4, x51_4, x52_4, x53_4, x54_4, x55_4, x56_4, x57_4, x58_4, x59_4, x60_4, x61_4, x62_4, x63_4) -> ((x0_0, x0_1, x0_2, x0_3, x0_4), (x1_0, x1_1, x1_2, x1_3, x1_4), (x2_0, x2_1, x2_2, x2_3, x2_4), (x3_0, x3_1, x3_2, x3_3, x3_4), (x4_0, x4_1, x4_2, x4_3, x4_4), (x5_0, x5_1, x5_2, x5_3, x5_4), (x6_0, x6_1, x6_2, x6_3, x6_4), (x7_0, x7_1, x7_2, x7_3, x7_4), (x8_0, x8_1, x8_2, x8_3, x8_4), (x9_0, x9_1, x9_2, x9_3, x9_4), (x10_0, x10_1, x10_2, x10_3, x10_4), (x11_0, x11_1, x11_2, x11_3, x11_4), (x12_0, x12_1, x12_2, x12_3, x12_4), (x13_0, x13_1, x13_2, x13_3, x13_4), (x14_0, x14_1, x14_2, x14_3, x14_4), (x15_0, x15_1, x15_2, x15_3, x15_4), (x16_0, x16_1, x16_2, x16_3, x16_4), (x17_0, x17_1, x17_2, x17_3, x17_4), (x18_0, x18_1, x18_2, x18_3, x18_4), (x19_0, x19_1, x19_2, x19_3, x19_4), (x20_0, x20_1, x20_2, x20_3, x20_4), (x21_0, x21_1, x21_2, x21_3, x21_4), (x22_0, x22_1, x22_2, x22_3, x22_4), (x23_0, x23_1, x23_2, x23_3, x23_4), (x24_0, x24_1, x24_2, x24_3, x24_4), (x25_0, x25_1, x25_2, x25_3, x25_4), (x26_0, x26_1, x26_2, x26_3, x26_4), (x27_0, x27_1, x27_2, x27_3, x27_4), (x28_0, x28_1, x28_2, x28_3, x28_4), (x29_0, x29_1, x29_2, x29_3, x29_4), (x30_0, x30_1, x30_2, x30_3, x30_4), (x31_0, x31_1, x31_2, x31_3, x31_4), (x32_0, x32_1, x32_2, x32_3, x32_4), (x33_0, x33_1, x33_2, x33_3, x33_4), (x34_0, x34_1, x34_2, x34_3, x34_4), (x35_0, x35_1, x35_2, x35_3, x35_4), (x36_0, x36_1, x36_2, x36_3, x36_4), (x37_0, x37_1, x37_2, x37_3, x37_4), (x38_0, x38_1, x38_2, x38_3, x38_4), (x39_0, x39_1, x39_2, x39_3, x39_4), (x40_0, x40_1, x40_2, x40_3, x40_4), (x41_0, x41_1, x41_2, x41_3, x41_4), (x42_0, x42_1, x42_2, x42_3, x42_4), (x43_0, x43_1, x43_2, x43_3, x43_4), (x44_0, x44_1, x44_2, x44_3, x44_4), (x45_0, x45_1, x45_2, x45_3, x45_4), (x46_0, x46_1, x46_2, x46_3, x46_4), (x47_0, x47_1, x47_2, x47_3, x47_4), (x48_0, x48_1, x48_2, x48_3, x48_4), (x49_0, x49_1, x49_2, x49_3, x49_4), (x50_0, x50_1, x50_2, x50_3, x50_4), (x51_0, x51_1, x51_2, x51_3, x51_4), (x52_0, x52_1, x52_2, x52_3, x52_4), (x53_0, x53_1, x53_2, x53_3, x53_4), (x54_0, x54_1, x54_2, x54_3, x54_4), (x55_0, x55_1, x55_2, x55_3, x55_4), (x56_0, x56_1, x56_2, x56_3, x56_4), (x57_0, x57_1, x57_2, x57_3, x57_4), (x58_0, x58_1, x58_2, x58_3, x58_4), (x59_0, x59_1, x59_2, x59_3, x59_4), (x60_0, x60_1, x60_2, x60_3, x60_4), (x61_0, x61_1, x61_2, x61_3, x61_4), (x62_0, x62_1, x62_2, x62_3, x62_4), (x63_0, x63_1, x63_2, x63_3, x63_4))
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance (Broadcast X64 a0, Broadcast X64 a1, Broadcast X64 a2, Broadcast X64 a3, Broadcast X64 a4) => Broadcast X64 (a0, a1, a2, a3, a4) where
  broadcast (x0, x1, x2, x3, x4) = MkTuple5X64 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3) (broadcast x4)
  {-# INLINE broadcast #-}
instance (SelectableF X64 a0, SelectableF X64 a1, SelectableF X64 a2, SelectableF X64 a3, SelectableF X64 a4) => SelectableF X64 (a0, a1, a2, a3, a4) where
  selectF !cond (MkTuple5X64 x0 x1 x2 x3 x4) (MkTuple5X64 y0 y1 y2 y3 y4) = MkTuple5X64 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3) (selectF cond x4 y4)
  {-# INLINE selectF #-}
instance (EquatableF X64 a0, EquatableF X64 a1, EquatableF X64 a2, EquatableF X64 a3, EquatableF X64 a4) => EquatableF X64 (a0, a1, a2, a3, a4) where
  eqF (MkTuple5X64 x0 x1 x2 x3 x4) (MkTuple5X64 y0 y1 y2 y3 y4) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3 B..&. eqF x4 y4
  neF (MkTuple5X64 x0 x1 x2 x3 x4) (MkTuple5X64 y0 y1 y2 y3 y4) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3 B..|. neF x4 y4
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X64 a0, UnaryShuffleT indices X64 a1, UnaryShuffleT indices X64 a2, UnaryShuffleT indices X64 a3, UnaryShuffleT indices X64 a4) => UnaryShuffleT indices X64 (a0, a1, a2, a3, a4) where
  unaryShuffle (MkTuple5X64 x0 x1 x2 x3 x4) = MkTuple5X64 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3) (unaryShuffle @indices x4)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X64 a0, BinaryShuffleT indices X64 a1, BinaryShuffleT indices X64 a2, BinaryShuffleT indices X64 a3, BinaryShuffleT indices X64 a4) => BinaryShuffleT indices X64 (a0, a1, a2, a3, a4) where
  binaryShuffle (MkTuple5X64 x0 x1 x2 x3 x4) (MkTuple5X64 y0 y1 y2 y3 y4) = MkTuple5X64 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3) (binaryShuffle @indices x4 y4)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X64 a0), Semigroup (X64 a1), Semigroup (X64 a2), Semigroup (X64 a3), Semigroup (X64 a4)) => Semigroup (X64 (a0, a1, a2, a3, a4)) where
  MkTuple5X64 x0 x1 x2 x3 x4 <> MkTuple5X64 y0 y1 y2 y3 y4 = MkTuple5X64 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3) (x4 <> y4)
  {-# INLINE (<>) #-}
instance (Monoid (X64 a0), Monoid (X64 a1), Monoid (X64 a2), Monoid (X64 a3), Monoid (X64 a4)) => Monoid (X64 (a0, a1, a2, a3, a4)) where
  mempty = MkTuple5X64 mempty mempty mempty mempty mempty
  {-# INLINE mempty #-}
data instance X64 (a0, a1, a2, a3, a4, a5) = MkTuple6X64 !(X64 a0) !(X64 a1) !(X64 a2) !(X64 a3) !(X64 a4) !(X64 a5)
instance (PackX64 X64 a0, PackX64 X64 a1, PackX64 X64 a2, PackX64 X64 a3, PackX64 X64 a4, PackX64 X64 a5) => PackX64 X64 (a0, a1, a2, a3, a4, a5) where
  mkX64 (x0_0, x0_1, x0_2, x0_3, x0_4, x0_5) (x1_0, x1_1, x1_2, x1_3, x1_4, x1_5) (x2_0, x2_1, x2_2, x2_3, x2_4, x2_5) (x3_0, x3_1, x3_2, x3_3, x3_4, x3_5) (x4_0, x4_1, x4_2, x4_3, x4_4, x4_5) (x5_0, x5_1, x5_2, x5_3, x5_4, x5_5) (x6_0, x6_1, x6_2, x6_3, x6_4, x6_5) (x7_0, x7_1, x7_2, x7_3, x7_4, x7_5) (x8_0, x8_1, x8_2, x8_3, x8_4, x8_5) (x9_0, x9_1, x9_2, x9_3, x9_4, x9_5) (x10_0, x10_1, x10_2, x10_3, x10_4, x10_5) (x11_0, x11_1, x11_2, x11_3, x11_4, x11_5) (x12_0, x12_1, x12_2, x12_3, x12_4, x12_5) (x13_0, x13_1, x13_2, x13_3, x13_4, x13_5) (x14_0, x14_1, x14_2, x14_3, x14_4, x14_5) (x15_0, x15_1, x15_2, x15_3, x15_4, x15_5) (x16_0, x16_1, x16_2, x16_3, x16_4, x16_5) (x17_0, x17_1, x17_2, x17_3, x17_4, x17_5) (x18_0, x18_1, x18_2, x18_3, x18_4, x18_5) (x19_0, x19_1, x19_2, x19_3, x19_4, x19_5) (x20_0, x20_1, x20_2, x20_3, x20_4, x20_5) (x21_0, x21_1, x21_2, x21_3, x21_4, x21_5) (x22_0, x22_1, x22_2, x22_3, x22_4, x22_5) (x23_0, x23_1, x23_2, x23_3, x23_4, x23_5) (x24_0, x24_1, x24_2, x24_3, x24_4, x24_5) (x25_0, x25_1, x25_2, x25_3, x25_4, x25_5) (x26_0, x26_1, x26_2, x26_3, x26_4, x26_5) (x27_0, x27_1, x27_2, x27_3, x27_4, x27_5) (x28_0, x28_1, x28_2, x28_3, x28_4, x28_5) (x29_0, x29_1, x29_2, x29_3, x29_4, x29_5) (x30_0, x30_1, x30_2, x30_3, x30_4, x30_5) (x31_0, x31_1, x31_2, x31_3, x31_4, x31_5) (x32_0, x32_1, x32_2, x32_3, x32_4, x32_5) (x33_0, x33_1, x33_2, x33_3, x33_4, x33_5) (x34_0, x34_1, x34_2, x34_3, x34_4, x34_5) (x35_0, x35_1, x35_2, x35_3, x35_4, x35_5) (x36_0, x36_1, x36_2, x36_3, x36_4, x36_5) (x37_0, x37_1, x37_2, x37_3, x37_4, x37_5) (x38_0, x38_1, x38_2, x38_3, x38_4, x38_5) (x39_0, x39_1, x39_2, x39_3, x39_4, x39_5) (x40_0, x40_1, x40_2, x40_3, x40_4, x40_5) (x41_0, x41_1, x41_2, x41_3, x41_4, x41_5) (x42_0, x42_1, x42_2, x42_3, x42_4, x42_5) (x43_0, x43_1, x43_2, x43_3, x43_4, x43_5) (x44_0, x44_1, x44_2, x44_3, x44_4, x44_5) (x45_0, x45_1, x45_2, x45_3, x45_4, x45_5) (x46_0, x46_1, x46_2, x46_3, x46_4, x46_5) (x47_0, x47_1, x47_2, x47_3, x47_4, x47_5) (x48_0, x48_1, x48_2, x48_3, x48_4, x48_5) (x49_0, x49_1, x49_2, x49_3, x49_4, x49_5) (x50_0, x50_1, x50_2, x50_3, x50_4, x50_5) (x51_0, x51_1, x51_2, x51_3, x51_4, x51_5) (x52_0, x52_1, x52_2, x52_3, x52_4, x52_5) (x53_0, x53_1, x53_2, x53_3, x53_4, x53_5) (x54_0, x54_1, x54_2, x54_3, x54_4, x54_5) (x55_0, x55_1, x55_2, x55_3, x55_4, x55_5) (x56_0, x56_1, x56_2, x56_3, x56_4, x56_5) (x57_0, x57_1, x57_2, x57_3, x57_4, x57_5) (x58_0, x58_1, x58_2, x58_3, x58_4, x58_5) (x59_0, x59_1, x59_2, x59_3, x59_4, x59_5) (x60_0, x60_1, x60_2, x60_3, x60_4, x60_5) (x61_0, x61_1, x61_2, x61_3, x61_4, x61_5) (x62_0, x62_1, x62_2, x62_3, x62_4, x62_5) (x63_0, x63_1, x63_2, x63_3, x63_4, x63_5) = MkTuple6X64 (mkX64 x0_0 x1_0 x2_0 x3_0 x4_0 x5_0 x6_0 x7_0 x8_0 x9_0 x10_0 x11_0 x12_0 x13_0 x14_0 x15_0 x16_0 x17_0 x18_0 x19_0 x20_0 x21_0 x22_0 x23_0 x24_0 x25_0 x26_0 x27_0 x28_0 x29_0 x30_0 x31_0 x32_0 x33_0 x34_0 x35_0 x36_0 x37_0 x38_0 x39_0 x40_0 x41_0 x42_0 x43_0 x44_0 x45_0 x46_0 x47_0 x48_0 x49_0 x50_0 x51_0 x52_0 x53_0 x54_0 x55_0 x56_0 x57_0 x58_0 x59_0 x60_0 x61_0 x62_0 x63_0) (mkX64 x0_1 x1_1 x2_1 x3_1 x4_1 x5_1 x6_1 x7_1 x8_1 x9_1 x10_1 x11_1 x12_1 x13_1 x14_1 x15_1 x16_1 x17_1 x18_1 x19_1 x20_1 x21_1 x22_1 x23_1 x24_1 x25_1 x26_1 x27_1 x28_1 x29_1 x30_1 x31_1 x32_1 x33_1 x34_1 x35_1 x36_1 x37_1 x38_1 x39_1 x40_1 x41_1 x42_1 x43_1 x44_1 x45_1 x46_1 x47_1 x48_1 x49_1 x50_1 x51_1 x52_1 x53_1 x54_1 x55_1 x56_1 x57_1 x58_1 x59_1 x60_1 x61_1 x62_1 x63_1) (mkX64 x0_2 x1_2 x2_2 x3_2 x4_2 x5_2 x6_2 x7_2 x8_2 x9_2 x10_2 x11_2 x12_2 x13_2 x14_2 x15_2 x16_2 x17_2 x18_2 x19_2 x20_2 x21_2 x22_2 x23_2 x24_2 x25_2 x26_2 x27_2 x28_2 x29_2 x30_2 x31_2 x32_2 x33_2 x34_2 x35_2 x36_2 x37_2 x38_2 x39_2 x40_2 x41_2 x42_2 x43_2 x44_2 x45_2 x46_2 x47_2 x48_2 x49_2 x50_2 x51_2 x52_2 x53_2 x54_2 x55_2 x56_2 x57_2 x58_2 x59_2 x60_2 x61_2 x62_2 x63_2) (mkX64 x0_3 x1_3 x2_3 x3_3 x4_3 x5_3 x6_3 x7_3 x8_3 x9_3 x10_3 x11_3 x12_3 x13_3 x14_3 x15_3 x16_3 x17_3 x18_3 x19_3 x20_3 x21_3 x22_3 x23_3 x24_3 x25_3 x26_3 x27_3 x28_3 x29_3 x30_3 x31_3 x32_3 x33_3 x34_3 x35_3 x36_3 x37_3 x38_3 x39_3 x40_3 x41_3 x42_3 x43_3 x44_3 x45_3 x46_3 x47_3 x48_3 x49_3 x50_3 x51_3 x52_3 x53_3 x54_3 x55_3 x56_3 x57_3 x58_3 x59_3 x60_3 x61_3 x62_3 x63_3) (mkX64 x0_4 x1_4 x2_4 x3_4 x4_4 x5_4 x6_4 x7_4 x8_4 x9_4 x10_4 x11_4 x12_4 x13_4 x14_4 x15_4 x16_4 x17_4 x18_4 x19_4 x20_4 x21_4 x22_4 x23_4 x24_4 x25_4 x26_4 x27_4 x28_4 x29_4 x30_4 x31_4 x32_4 x33_4 x34_4 x35_4 x36_4 x37_4 x38_4 x39_4 x40_4 x41_4 x42_4 x43_4 x44_4 x45_4 x46_4 x47_4 x48_4 x49_4 x50_4 x51_4 x52_4 x53_4 x54_4 x55_4 x56_4 x57_4 x58_4 x59_4 x60_4 x61_4 x62_4 x63_4) (mkX64 x0_5 x1_5 x2_5 x3_5 x4_5 x5_5 x6_5 x7_5 x8_5 x9_5 x10_5 x11_5 x12_5 x13_5 x14_5 x15_5 x16_5 x17_5 x18_5 x19_5 x20_5 x21_5 x22_5 x23_5 x24_5 x25_5 x26_5 x27_5 x28_5 x29_5 x30_5 x31_5 x32_5 x33_5 x34_5 x35_5 x36_5 x37_5 x38_5 x39_5 x40_5 x41_5 x42_5 x43_5 x44_5 x45_5 x46_5 x47_5 x48_5 x49_5 x50_5 x51_5 x52_5 x53_5 x54_5 x55_5 x56_5 x57_5 x58_5 x59_5 x60_5 x61_5 x62_5 x63_5)
  unpackX64 (MkTuple6X64 v0 v1 v2 v3 v4 v5) = case unpackX64 v0 of (x0_0, x1_0, x2_0, x3_0, x4_0, x5_0, x6_0, x7_0, x8_0, x9_0, x10_0, x11_0, x12_0, x13_0, x14_0, x15_0, x16_0, x17_0, x18_0, x19_0, x20_0, x21_0, x22_0, x23_0, x24_0, x25_0, x26_0, x27_0, x28_0, x29_0, x30_0, x31_0, x32_0, x33_0, x34_0, x35_0, x36_0, x37_0, x38_0, x39_0, x40_0, x41_0, x42_0, x43_0, x44_0, x45_0, x46_0, x47_0, x48_0, x49_0, x50_0, x51_0, x52_0, x53_0, x54_0, x55_0, x56_0, x57_0, x58_0, x59_0, x60_0, x61_0, x62_0, x63_0) -> case unpackX64 v1 of (x0_1, x1_1, x2_1, x3_1, x4_1, x5_1, x6_1, x7_1, x8_1, x9_1, x10_1, x11_1, x12_1, x13_1, x14_1, x15_1, x16_1, x17_1, x18_1, x19_1, x20_1, x21_1, x22_1, x23_1, x24_1, x25_1, x26_1, x27_1, x28_1, x29_1, x30_1, x31_1, x32_1, x33_1, x34_1, x35_1, x36_1, x37_1, x38_1, x39_1, x40_1, x41_1, x42_1, x43_1, x44_1, x45_1, x46_1, x47_1, x48_1, x49_1, x50_1, x51_1, x52_1, x53_1, x54_1, x55_1, x56_1, x57_1, x58_1, x59_1, x60_1, x61_1, x62_1, x63_1) -> case unpackX64 v2 of (x0_2, x1_2, x2_2, x3_2, x4_2, x5_2, x6_2, x7_2, x8_2, x9_2, x10_2, x11_2, x12_2, x13_2, x14_2, x15_2, x16_2, x17_2, x18_2, x19_2, x20_2, x21_2, x22_2, x23_2, x24_2, x25_2, x26_2, x27_2, x28_2, x29_2, x30_2, x31_2, x32_2, x33_2, x34_2, x35_2, x36_2, x37_2, x38_2, x39_2, x40_2, x41_2, x42_2, x43_2, x44_2, x45_2, x46_2, x47_2, x48_2, x49_2, x50_2, x51_2, x52_2, x53_2, x54_2, x55_2, x56_2, x57_2, x58_2, x59_2, x60_2, x61_2, x62_2, x63_2) -> case unpackX64 v3 of (x0_3, x1_3, x2_3, x3_3, x4_3, x5_3, x6_3, x7_3, x8_3, x9_3, x10_3, x11_3, x12_3, x13_3, x14_3, x15_3, x16_3, x17_3, x18_3, x19_3, x20_3, x21_3, x22_3, x23_3, x24_3, x25_3, x26_3, x27_3, x28_3, x29_3, x30_3, x31_3, x32_3, x33_3, x34_3, x35_3, x36_3, x37_3, x38_3, x39_3, x40_3, x41_3, x42_3, x43_3, x44_3, x45_3, x46_3, x47_3, x48_3, x49_3, x50_3, x51_3, x52_3, x53_3, x54_3, x55_3, x56_3, x57_3, x58_3, x59_3, x60_3, x61_3, x62_3, x63_3) -> case unpackX64 v4 of (x0_4, x1_4, x2_4, x3_4, x4_4, x5_4, x6_4, x7_4, x8_4, x9_4, x10_4, x11_4, x12_4, x13_4, x14_4, x15_4, x16_4, x17_4, x18_4, x19_4, x20_4, x21_4, x22_4, x23_4, x24_4, x25_4, x26_4, x27_4, x28_4, x29_4, x30_4, x31_4, x32_4, x33_4, x34_4, x35_4, x36_4, x37_4, x38_4, x39_4, x40_4, x41_4, x42_4, x43_4, x44_4, x45_4, x46_4, x47_4, x48_4, x49_4, x50_4, x51_4, x52_4, x53_4, x54_4, x55_4, x56_4, x57_4, x58_4, x59_4, x60_4, x61_4, x62_4, x63_4) -> case unpackX64 v5 of (x0_5, x1_5, x2_5, x3_5, x4_5, x5_5, x6_5, x7_5, x8_5, x9_5, x10_5, x11_5, x12_5, x13_5, x14_5, x15_5, x16_5, x17_5, x18_5, x19_5, x20_5, x21_5, x22_5, x23_5, x24_5, x25_5, x26_5, x27_5, x28_5, x29_5, x30_5, x31_5, x32_5, x33_5, x34_5, x35_5, x36_5, x37_5, x38_5, x39_5, x40_5, x41_5, x42_5, x43_5, x44_5, x45_5, x46_5, x47_5, x48_5, x49_5, x50_5, x51_5, x52_5, x53_5, x54_5, x55_5, x56_5, x57_5, x58_5, x59_5, x60_5, x61_5, x62_5, x63_5) -> ((x0_0, x0_1, x0_2, x0_3, x0_4, x0_5), (x1_0, x1_1, x1_2, x1_3, x1_4, x1_5), (x2_0, x2_1, x2_2, x2_3, x2_4, x2_5), (x3_0, x3_1, x3_2, x3_3, x3_4, x3_5), (x4_0, x4_1, x4_2, x4_3, x4_4, x4_5), (x5_0, x5_1, x5_2, x5_3, x5_4, x5_5), (x6_0, x6_1, x6_2, x6_3, x6_4, x6_5), (x7_0, x7_1, x7_2, x7_3, x7_4, x7_5), (x8_0, x8_1, x8_2, x8_3, x8_4, x8_5), (x9_0, x9_1, x9_2, x9_3, x9_4, x9_5), (x10_0, x10_1, x10_2, x10_3, x10_4, x10_5), (x11_0, x11_1, x11_2, x11_3, x11_4, x11_5), (x12_0, x12_1, x12_2, x12_3, x12_4, x12_5), (x13_0, x13_1, x13_2, x13_3, x13_4, x13_5), (x14_0, x14_1, x14_2, x14_3, x14_4, x14_5), (x15_0, x15_1, x15_2, x15_3, x15_4, x15_5), (x16_0, x16_1, x16_2, x16_3, x16_4, x16_5), (x17_0, x17_1, x17_2, x17_3, x17_4, x17_5), (x18_0, x18_1, x18_2, x18_3, x18_4, x18_5), (x19_0, x19_1, x19_2, x19_3, x19_4, x19_5), (x20_0, x20_1, x20_2, x20_3, x20_4, x20_5), (x21_0, x21_1, x21_2, x21_3, x21_4, x21_5), (x22_0, x22_1, x22_2, x22_3, x22_4, x22_5), (x23_0, x23_1, x23_2, x23_3, x23_4, x23_5), (x24_0, x24_1, x24_2, x24_3, x24_4, x24_5), (x25_0, x25_1, x25_2, x25_3, x25_4, x25_5), (x26_0, x26_1, x26_2, x26_3, x26_4, x26_5), (x27_0, x27_1, x27_2, x27_3, x27_4, x27_5), (x28_0, x28_1, x28_2, x28_3, x28_4, x28_5), (x29_0, x29_1, x29_2, x29_3, x29_4, x29_5), (x30_0, x30_1, x30_2, x30_3, x30_4, x30_5), (x31_0, x31_1, x31_2, x31_3, x31_4, x31_5), (x32_0, x32_1, x32_2, x32_3, x32_4, x32_5), (x33_0, x33_1, x33_2, x33_3, x33_4, x33_5), (x34_0, x34_1, x34_2, x34_3, x34_4, x34_5), (x35_0, x35_1, x35_2, x35_3, x35_4, x35_5), (x36_0, x36_1, x36_2, x36_3, x36_4, x36_5), (x37_0, x37_1, x37_2, x37_3, x37_4, x37_5), (x38_0, x38_1, x38_2, x38_3, x38_4, x38_5), (x39_0, x39_1, x39_2, x39_3, x39_4, x39_5), (x40_0, x40_1, x40_2, x40_3, x40_4, x40_5), (x41_0, x41_1, x41_2, x41_3, x41_4, x41_5), (x42_0, x42_1, x42_2, x42_3, x42_4, x42_5), (x43_0, x43_1, x43_2, x43_3, x43_4, x43_5), (x44_0, x44_1, x44_2, x44_3, x44_4, x44_5), (x45_0, x45_1, x45_2, x45_3, x45_4, x45_5), (x46_0, x46_1, x46_2, x46_3, x46_4, x46_5), (x47_0, x47_1, x47_2, x47_3, x47_4, x47_5), (x48_0, x48_1, x48_2, x48_3, x48_4, x48_5), (x49_0, x49_1, x49_2, x49_3, x49_4, x49_5), (x50_0, x50_1, x50_2, x50_3, x50_4, x50_5), (x51_0, x51_1, x51_2, x51_3, x51_4, x51_5), (x52_0, x52_1, x52_2, x52_3, x52_4, x52_5), (x53_0, x53_1, x53_2, x53_3, x53_4, x53_5), (x54_0, x54_1, x54_2, x54_3, x54_4, x54_5), (x55_0, x55_1, x55_2, x55_3, x55_4, x55_5), (x56_0, x56_1, x56_2, x56_3, x56_4, x56_5), (x57_0, x57_1, x57_2, x57_3, x57_4, x57_5), (x58_0, x58_1, x58_2, x58_3, x58_4, x58_5), (x59_0, x59_1, x59_2, x59_3, x59_4, x59_5), (x60_0, x60_1, x60_2, x60_3, x60_4, x60_5), (x61_0, x61_1, x61_2, x61_3, x61_4, x61_5), (x62_0, x62_1, x62_2, x62_3, x62_4, x62_5), (x63_0, x63_1, x63_2, x63_3, x63_4, x63_5))
  {-# INLINE mkX64 #-}
  {-# INLINE unpackX64 #-}
instance (Broadcast X64 a0, Broadcast X64 a1, Broadcast X64 a2, Broadcast X64 a3, Broadcast X64 a4, Broadcast X64 a5) => Broadcast X64 (a0, a1, a2, a3, a4, a5) where
  broadcast (x0, x1, x2, x3, x4, x5) = MkTuple6X64 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3) (broadcast x4) (broadcast x5)
  {-# INLINE broadcast #-}
instance (SelectableF X64 a0, SelectableF X64 a1, SelectableF X64 a2, SelectableF X64 a3, SelectableF X64 a4, SelectableF X64 a5) => SelectableF X64 (a0, a1, a2, a3, a4, a5) where
  selectF !cond (MkTuple6X64 x0 x1 x2 x3 x4 x5) (MkTuple6X64 y0 y1 y2 y3 y4 y5) = MkTuple6X64 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3) (selectF cond x4 y4) (selectF cond x5 y5)
  {-# INLINE selectF #-}
instance (EquatableF X64 a0, EquatableF X64 a1, EquatableF X64 a2, EquatableF X64 a3, EquatableF X64 a4, EquatableF X64 a5) => EquatableF X64 (a0, a1, a2, a3, a4, a5) where
  eqF (MkTuple6X64 x0 x1 x2 x3 x4 x5) (MkTuple6X64 y0 y1 y2 y3 y4 y5) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3 B..&. eqF x4 y4 B..&. eqF x5 y5
  neF (MkTuple6X64 x0 x1 x2 x3 x4 x5) (MkTuple6X64 y0 y1 y2 y3 y4 y5) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3 B..|. neF x4 y4 B..|. neF x5 y5
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X64 a0, UnaryShuffleT indices X64 a1, UnaryShuffleT indices X64 a2, UnaryShuffleT indices X64 a3, UnaryShuffleT indices X64 a4, UnaryShuffleT indices X64 a5) => UnaryShuffleT indices X64 (a0, a1, a2, a3, a4, a5) where
  unaryShuffle (MkTuple6X64 x0 x1 x2 x3 x4 x5) = MkTuple6X64 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3) (unaryShuffle @indices x4) (unaryShuffle @indices x5)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X64 a0, BinaryShuffleT indices X64 a1, BinaryShuffleT indices X64 a2, BinaryShuffleT indices X64 a3, BinaryShuffleT indices X64 a4, BinaryShuffleT indices X64 a5) => BinaryShuffleT indices X64 (a0, a1, a2, a3, a4, a5) where
  binaryShuffle (MkTuple6X64 x0 x1 x2 x3 x4 x5) (MkTuple6X64 y0 y1 y2 y3 y4 y5) = MkTuple6X64 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3) (binaryShuffle @indices x4 y4) (binaryShuffle @indices x5 y5)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X64 a0), Semigroup (X64 a1), Semigroup (X64 a2), Semigroup (X64 a3), Semigroup (X64 a4), Semigroup (X64 a5)) => Semigroup (X64 (a0, a1, a2, a3, a4, a5)) where
  MkTuple6X64 x0 x1 x2 x3 x4 x5 <> MkTuple6X64 y0 y1 y2 y3 y4 y5 = MkTuple6X64 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3) (x4 <> y4) (x5 <> y5)
  {-# INLINE (<>) #-}
instance (Monoid (X64 a0), Monoid (X64 a1), Monoid (X64 a2), Monoid (X64 a3), Monoid (X64 a4), Monoid (X64 a5)) => Monoid (X64 (a0, a1, a2, a3, a4, a5)) where
  mempty = MkTuple6X64 mempty mempty mempty mempty mempty mempty
  {-# INLINE mempty #-}
instance (PackX64 X64 a, PackX64 X64 b) => LiftSIMD X64 a b where
  liftSIMD f !v = case unpackX64 v of (x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31, x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47, x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63) -> mkX64 (f x0) (f x1) (f x2) (f x3) (f x4) (f x5) (f x6) (f x7) (f x8) (f x9) (f x10) (f x11) (f x12) (f x13) (f x14) (f x15) (f x16) (f x17) (f x18) (f x19) (f x20) (f x21) (f x22) (f x23) (f x24) (f x25) (f x26) (f x27) (f x28) (f x29) (f x30) (f x31) (f x32) (f x33) (f x34) (f x35) (f x36) (f x37) (f x38) (f x39) (f x40) (f x41) (f x42) (f x43) (f x44) (f x45) (f x46) (f x47) (f x48) (f x49) (f x50) (f x51) (f x52) (f x53) (f x54) (f x55) (f x56) (f x57) (f x58) (f x59) (f x60) (f x61) (f x62) (f x63)
  {-# INLINE liftSIMD #-}
instance (PackX64 X64 a, PackX64 X64 b, PackX64 X64 c) => LiftSIMD2 X64 a b c where
  liftSIMD2 f !u !v = case unpackX64 u of (x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26, x27, x28, x29, x30, x31, x32, x33, x34, x35, x36, x37, x38, x39, x40, x41, x42, x43, x44, x45, x46, x47, x48, x49, x50, x51, x52, x53, x54, x55, x56, x57, x58, x59, x60, x61, x62, x63) -> case unpackX64 v of (y0, y1, y2, y3, y4, y5, y6, y7, y8, y9, y10, y11, y12, y13, y14, y15, y16, y17, y18, y19, y20, y21, y22, y23, y24, y25, y26, y27, y28, y29, y30, y31, y32, y33, y34, y35, y36, y37, y38, y39, y40, y41, y42, y43, y44, y45, y46, y47, y48, y49, y50, y51, y52, y53, y54, y55, y56, y57, y58, y59, y60, y61, y62, y63) -> mkX64 (f x0 y0) (f x1 y1) (f x2 y2) (f x3 y3) (f x4 y4) (f x5 y5) (f x6 y6) (f x7 y7) (f x8 y8) (f x9 y9) (f x10 y10) (f x11 y11) (f x12 y12) (f x13 y13) (f x14 y14) (f x15 y15) (f x16 y16) (f x17 y17) (f x18 y18) (f x19 y19) (f x20 y20) (f x21 y21) (f x22 y22) (f x23 y23) (f x24 y24) (f x25 y25) (f x26 y26) (f x27 y27) (f x28 y28) (f x29 y29) (f x30 y30) (f x31 y31) (f x32 y32) (f x33 y33) (f x34 y34) (f x35 y35) (f x36 y36) (f x37 y37) (f x38 y38) (f x39 y39) (f x40 y40) (f x41 y41) (f x42 y42) (f x43 y43) (f x44 y44) (f x45 y45) (f x46 y46) (f x47 y47) (f x48 y48) (f x49 y49) (f x50 y50) (f x51 y51) (f x52 y52) (f x53 y53) (f x54 y54) (f x55 y55) (f x56 y56) (f x57 y57) (f x58 y58) (f x59 y59) (f x60 y60) (f x61 y61) (f x62 y62) (f x63 y63)
  {-# INLINE liftSIMD2 #-}
instance LiftConstructor X64 where
  mkTuple2 = MkTuple2X64
  mkTuple3 = MkTuple3X64
  mkTuple4 = MkTuple4X64
  mkTuple5 = MkTuple5X64
  mkTuple6 = MkTuple6X64
  deconstructTuple2 (MkTuple2X64 v0 v1) = (v0, v1)
  deconstructTuple3 (MkTuple3X64 v0 v1 v2) = (v0, v1, v2)
  deconstructTuple4 (MkTuple4X64 v0 v1 v2 v3) = (v0, v1, v2, v3)
  deconstructTuple5 (MkTuple5X64 v0 v1 v2 v3 v4) = (v0, v1, v2, v3, v4)
  deconstructTuple6 (MkTuple6X64 v0 v1 v2 v3 v4 v5) = (v0, v1, v2, v3, v4, v5)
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
  mkComplex = MkComplexX64
  deconstructComplex (MkComplexX64 x y) = (x, y)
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
instance (Broadcast X64 a, SelectableF X64 a) => LiftMaybe X64 a where
  mkMaybe = MkMaybeX64
  mkJust = MkMaybeX64 (broadcast True)
  isJust' (MkMaybeX64 x _) = x
  fromJust' (MkMaybeX64 _ y) = y
  fromMaybe' x (MkMaybeX64 y z) = selectF y z x
  maybe' d f (MkMaybeX64 x y) = select x (f y) d
  fmapMaybe f (MkMaybeX64 x y) = MkMaybeX64 x (f y)
  lift2Maybe f (MkMaybeX64 x y) (MkMaybeX64 u v) = MkMaybeX64 (x B..&. u) (f y v)
  bindMaybe (MkMaybeX64 x y) f = case f y of MkMaybeX64 u v -> MkMaybeX64 (x B..&. u) v
  joinMaybe (MkMaybeX64 x (MkMaybeX64 y z)) = MkMaybeX64 (x B..&. y) z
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
deriving via WrappedMulti X64 a instance SelectableF X64 a => Selectable (X64 a)
deriving via WrappedMulti X64 a instance NumF X64 a => Num (X64 a)
deriving via WrappedMulti X64 a instance FractionalF X64 a => Fractional (X64 a)
deriving via WrappedMulti X64 a instance FloatingF X64 a => Floating (X64 a)
