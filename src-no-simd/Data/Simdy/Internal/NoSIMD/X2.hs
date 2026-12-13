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
module Data.Simdy.Internal.NoSIMD.X2 where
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
import qualified GHC.Exts
import           GHC.Exts (Ptr (..), Float (..), Double (..), coerce, (+#), IsList (..), Word8#, Word16#, Word32#, Word64#)
import           GHC.Int
import           GHC.IO
import           GHC.TypeError (Unsatisfiable, ErrorMessage (Text))
import           GHC.Word
import           Prelude hiding (not, (&&), (||), (==), (<), (<=), (>), (>=), min, max)
import qualified Prelude
-- | @'X2' a@ is a fixed-length vector of length 2.
--
-- Conceptually, @data 'X2' a = 'MkX2' !a !a@.
--
-- You can access the elements by 'mkX2', 'packX2' and 'unpackX2'.
data family X2 a
instance KnownSIMDLength X2 where
  type SIMDLength X2 = 2
  simdLength = 2
  {-# INLINE simdLength #-}
newtype instance X2 Bool = MkBoolX2 Word8
type instance Mask (X2 a) = X2 Bool
instance MaskIsLiftedBool X2 a
instance Boolean (X2 Bool) where
  (MkBoolX2 x) .&. (MkBoolX2 y) = MkBoolX2 (x .&. y)
  (MkBoolX2 x) .|. (MkBoolX2 y) = MkBoolX2 (x .|. y)
  xor (MkBoolX2 x) (MkBoolX2 y) = MkBoolX2 (xor x y)
  complement (MkBoolX2 x) = MkBoolX2 (0x3 - x)
deriving via WrappedMulti X2 a instance EquatableF X2 a => Equatable (X2 a)
deriving via WrappedMulti X2 a instance OrderedF X2 a => Ordered (X2 a)
instance PackX2 X2 a => IsList (X2 a) where
  type Item (X2 a) = a
  toList = toListX2
  fromList = fromListX2
  {-# INLINE toList #-}
  {-# INLINE fromList #-}
instance PackX2 X2 Bool where
  mkX2 !x0 !x1 = MkBoolX2 ((if x0 then 0x1 else 0) .|. (if x1 then 0x2 else 0))
  unpackX2 (MkBoolX2 !x) = (testBit x 0, testBit x 1)
instance Broadcast X2 Bool where
  broadcast False = MkBoolX2 0
  broadcast True = MkBoolX2 0x3
  {-# INLINE broadcast #-}
instance SelectableF X2 Bool where
  selectF (MkBoolX2 !cond) (MkBoolX2 !x) (MkBoolX2 !y) = MkBoolX2 ((cond .&. x) .|. (complement cond .&. y))
  {-# INLINE selectF #-}
instance BooleanReduction X2 where
  horizontalAndBool (MkBoolX2 !cond) = cond Prelude.== 0x3
  horizontalOrBool (MkBoolX2 !cond) = cond Prelude./= 0
  {-# INLINE horizontalAndBool #-}
  {-# INLINE horizontalOrBool #-}
instance PackMask X2 where
  maskToNatural (MkBoolX2 x) = fromIntegral x
  maskFromNatural x = MkBoolX2 (fromIntegral x .&. 0x3)
  maskToInteger (MkBoolX2 x) = toInteger x
  maskFromInteger x = MkBoolX2 (fromInteger x .&. 0x3)
  {-# INLINE maskToNatural #-}
  {-# INLINE maskFromNatural #-}
  {-# INLINE maskToInteger #-}
  {-# INLINE maskFromInteger #-}
instance EquatableF X2 Bool where
  eqF (MkBoolX2 x) (MkBoolX2 y) = MkBoolX2 (0x3 - xor x y)
  neF (MkBoolX2 x) (MkBoolX2 y) = MkBoolX2 (x `xor` y)
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance PackMask8 X2 where
  maskToWord8 = coerce
  maskFromWord8 x = MkBoolX2 (x .&. 0x3)
  {-# INLINE maskToWord8 #-}
  {-# INLINE maskFromWord8 #-}
instance (AllLessThan indices 2, ShuffleMany Word8# indices) => UnaryShuffleT indices X2 Bool where
  unaryShuffle (MkBoolX2 (W8# x)) = MkBoolX2 (W8# (shuffleMany# @_ @_ @indices (\_ -> x)))
  {-# INLINE unaryShuffle #-}
instance (AllLessThan indices 4, ShuffleMany Word8# indices) => BinaryShuffleT indices X2 Bool where
  binaryShuffle (MkBoolX2 (W8# x0)) (MkBoolX2 (W8# x1)) = MkBoolX2 (W8# (shuffleMany# @_ @_ @indices (\case { 0 -> x0; _ -> x1 })))
  {-# INLINE binaryShuffle #-}
data instance X2 Float = MkFloatX2WithElems !Float !Float
instance PackX2 X2 Float where
  mkX2 = MkFloatX2WithElems
  unpackX2 (MkFloatX2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Float where
  broadcast !x = MkFloatX2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Float where
  selectF (MkBoolX2 !cond) (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Float i0, Pick Float i1) => UnaryShuffleT [i0, i1] X2 Float where
  unaryShuffle (MkFloatX2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkFloatX2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Float i0, Pick Float i1) => BinaryShuffleT [i0, i1] X2 Float where
  binaryShuffle (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkFloatX2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Float where
  eqF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Float where
  ltF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Float) where
  type MinMaxIsCompatibleWithOrd (X2 Float) = Unsatisfiable (Text "This instance is not compatible with the min/max functions in Ord")
  min (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (min x0 y0) (min x1 y1)
  max (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (max x0 y0) (max x1 y1)
  minimumNumber (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (minimumNumber x0 y0) (minimumNumber x1 y1)
  maximumNumber (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (maximumNumber x0 y0) (maximumNumber x1 y1)
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
-- | Lane-wise negation of @X2 Float@.
-- This is a monomorphic function (rather than a class method) so that
-- rewrite rules can turn negated products into fused multiply-add operations.
negateX2Float :: X2 Float -> X2 Float
negateX2Float (MkFloatX2WithElems x0 x1) = MkFloatX2WithElems (- x0) (- x1)
#if defined(USE_FMA)
{-# INLINE [0] negateX2Float #-}
#else
{-# INLINE negateX2Float #-}
#endif
instance NumF X2 Float where
  plusF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (x0 + y0) (x1 + y1)
  minusF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (x0 - y0) (x1 - y1)
  timesF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (x0 * y0) (x1 * y1)
  negateF = negateX2Float
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance FractionalF X2 Float where
  divideF (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) = MkFloatX2WithElems (x0 / y0) (x1 / y1)
  recipF (MkFloatX2WithElems x0 x1) = MkFloatX2WithElems (recip x0) (recip x1)
  {-# INLINE divideF #-}
  {-# INLINE recipF #-}
instance FloatingF X2 Float where
  sqrtF (MkFloatX2WithElems x0 x1) = MkFloatX2WithElems (sqrt x0) (sqrt x1)
  {-# INLINE sqrtF #-}
instance HasFMA => FusedMultiplyAdd (X2 Float) where
#if defined(USE_FMA)
  fusedMultiplyAdd (MkFloatX2WithElems x0 x1) (MkFloatX2WithElems y0 y1) (MkFloatX2WithElems z0 z1) = MkFloatX2WithElems (fusedMultiplyAdd x0 y0 z0) (fusedMultiplyAdd x1 y1 z1)
  {-# INLINE fusedMultiplyAdd #-}
#else
  fusedMultiplyAdd _ _ _ = fmaIsDisabled
#endif
#if defined(USE_FMA)
{-# RULES
"Fusible/*+/X2 Float" forall a b c.
  a F.* b F.+ c = fusedMultiplyAdd a b c :: X2 Float
"Fusible/*-/X2 Float" forall a b c.
  a F.* b F.- c = fusedMultiplyAdd a b (negateX2Float c) :: X2 Float
"Fusible/-*+/X2 Float" forall a b c.
  negateX2Float (a F.* b) F.+ c = fusedMultiplyAdd (negateX2Float a) b c :: X2 Float
"Fusible/-*-/X2 Float" forall a b c.
  negateX2Float (a F.* b) F.- c = fusedMultiplyAdd (negateX2Float a) b (negateX2Float c) :: X2 Float
"Fusible/+*/X2 Float" forall a b c.
  a F.+ b F.* c = fusedMultiplyAdd b c a :: X2 Float
"Fusible/-*/X2 Float" forall a b c.
  a F.- b F.* c = fusedMultiplyAdd (negateX2Float b) c a :: X2 Float
  #-}
#endif
instance EnumFromZero_ X2 Float where
  enumFromZero = MkFloatX2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Float where
  indexByteArraySIMD# ba i = MkFloatX2WithElems (F# (GHC.Exts.indexFloatArray# ba i)) (F# (GHC.Exts.indexFloatArray# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readFloatArray# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readFloatArray# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkFloatX2WithElems (F# x0) (F# x1) #)
  writeByteArraySIMD# mba i (MkFloatX2WithElems (F# x0) (F# x1)) s0 = case GHC.Exts.writeFloatArray# mba i x0 s0 of s1 -> GHC.Exts.writeFloatArray# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Float where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readFloatOffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readFloatOffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkFloatX2WithElems (F# x0) (F# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkFloatX2WithElems (F# x0) (F# x1)) = IO (\s0 -> case GHC.Exts.writeFloatOffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeFloatOffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X2 Double = MkDoubleX2WithElems !Double !Double
instance PackX2 X2 Double where
  mkX2 = MkDoubleX2WithElems
  unpackX2 (MkDoubleX2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Double where
  broadcast !x = MkDoubleX2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Double where
  selectF (MkBoolX2 !cond) (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Double i0, Pick Double i1) => UnaryShuffleT [i0, i1] X2 Double where
  unaryShuffle (MkDoubleX2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkDoubleX2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Double i0, Pick Double i1) => BinaryShuffleT [i0, i1] X2 Double where
  binaryShuffle (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkDoubleX2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Double where
  eqF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Double where
  ltF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Double) where
  type MinMaxIsCompatibleWithOrd (X2 Double) = Unsatisfiable (Text "This instance is not compatible with the min/max functions in Ord")
  min (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (min x0 y0) (min x1 y1)
  max (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (max x0 y0) (max x1 y1)
  minimumNumber (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (minimumNumber x0 y0) (minimumNumber x1 y1)
  maximumNumber (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (maximumNumber x0 y0) (maximumNumber x1 y1)
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
-- | Lane-wise negation of @X2 Double@.
-- This is a monomorphic function (rather than a class method) so that
-- rewrite rules can turn negated products into fused multiply-add operations.
negateX2Double :: X2 Double -> X2 Double
negateX2Double (MkDoubleX2WithElems x0 x1) = MkDoubleX2WithElems (- x0) (- x1)
#if defined(USE_FMA)
{-# INLINE [0] negateX2Double #-}
#else
{-# INLINE negateX2Double #-}
#endif
instance NumF X2 Double where
  plusF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (x0 + y0) (x1 + y1)
  minusF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (x0 - y0) (x1 - y1)
  timesF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (x0 * y0) (x1 * y1)
  negateF = negateX2Double
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance FractionalF X2 Double where
  divideF (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) = MkDoubleX2WithElems (x0 / y0) (x1 / y1)
  recipF (MkDoubleX2WithElems x0 x1) = MkDoubleX2WithElems (recip x0) (recip x1)
  {-# INLINE divideF #-}
  {-# INLINE recipF #-}
instance FloatingF X2 Double where
  sqrtF (MkDoubleX2WithElems x0 x1) = MkDoubleX2WithElems (sqrt x0) (sqrt x1)
  {-# INLINE sqrtF #-}
instance HasFMA => FusedMultiplyAdd (X2 Double) where
#if defined(USE_FMA)
  fusedMultiplyAdd (MkDoubleX2WithElems x0 x1) (MkDoubleX2WithElems y0 y1) (MkDoubleX2WithElems z0 z1) = MkDoubleX2WithElems (fusedMultiplyAdd x0 y0 z0) (fusedMultiplyAdd x1 y1 z1)
  {-# INLINE fusedMultiplyAdd #-}
#else
  fusedMultiplyAdd _ _ _ = fmaIsDisabled
#endif
#if defined(USE_FMA)
{-# RULES
"Fusible/*+/X2 Double" forall a b c.
  a F.* b F.+ c = fusedMultiplyAdd a b c :: X2 Double
"Fusible/*-/X2 Double" forall a b c.
  a F.* b F.- c = fusedMultiplyAdd a b (negateX2Double c) :: X2 Double
"Fusible/-*+/X2 Double" forall a b c.
  negateX2Double (a F.* b) F.+ c = fusedMultiplyAdd (negateX2Double a) b c :: X2 Double
"Fusible/-*-/X2 Double" forall a b c.
  negateX2Double (a F.* b) F.- c = fusedMultiplyAdd (negateX2Double a) b (negateX2Double c) :: X2 Double
"Fusible/+*/X2 Double" forall a b c.
  a F.+ b F.* c = fusedMultiplyAdd b c a :: X2 Double
"Fusible/-*/X2 Double" forall a b c.
  a F.- b F.* c = fusedMultiplyAdd (negateX2Double b) c a :: X2 Double
  #-}
#endif
instance EnumFromZero_ X2 Double where
  enumFromZero = MkDoubleX2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Double where
  indexByteArraySIMD# ba i = MkDoubleX2WithElems (D# (GHC.Exts.indexDoubleArray# ba i)) (D# (GHC.Exts.indexDoubleArray# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readDoubleArray# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readDoubleArray# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkDoubleX2WithElems (D# x0) (D# x1) #)
  writeByteArraySIMD# mba i (MkDoubleX2WithElems (D# x0) (D# x1)) s0 = case GHC.Exts.writeDoubleArray# mba i x0 s0 of s1 -> GHC.Exts.writeDoubleArray# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Double where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readDoubleOffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readDoubleOffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkDoubleX2WithElems (D# x0) (D# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkDoubleX2WithElems (D# x0) (D# x1)) = IO (\s0 -> case GHC.Exts.writeDoubleOffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeDoubleOffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
instance ImplementationDescription X2 where
  implementationDescription _ = "X2;maxBits=0"
data instance X2 Int8 = MkInt8X2WithElems !Int8 !Int8
instance PackX2 X2 Int8 where
  mkX2 = MkInt8X2WithElems
  unpackX2 (MkInt8X2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Int8 where
  broadcast !x = MkInt8X2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Int8 where
  selectF (MkBoolX2 !cond) (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Int8 i0, Pick Int8 i1) => UnaryShuffleT [i0, i1] X2 Int8 where
  unaryShuffle (MkInt8X2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkInt8X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Int8 i0, Pick Int8 i1) => BinaryShuffleT [i0, i1] X2 Int8 where
  binaryShuffle (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt8X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Int8 where
  eqF (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Int8 where
  ltF (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Int8) where
  type MinMaxIsCompatibleWithOrd (X2 Int8) = ()
  min (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (min x0 y0) (min x1 y1)
  max (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (max x0 y0) (max x1 y1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X2 Int8 where
  plusF (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (x0 + y0) (x1 + y1)
  minusF (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (x0 - y0) (x1 - y1)
  timesF (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (x0 * y0) (x1 * y1)
  negateF (MkInt8X2WithElems x0 x1) = MkInt8X2WithElems (- x0) (- x1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X2 Int8) where
  (MkInt8X2WithElems x0 x1) .&. (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (x0 .&. y0) (x1 .&. y1)
  (MkInt8X2WithElems x0 x1) .|. (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (x0 .|. y0) (x1 .|. y1)
  xor (MkInt8X2WithElems x0 x1) (MkInt8X2WithElems y0 y1) = MkInt8X2WithElems (xor x0 y0) (xor x1 y1)
  complement (MkInt8X2WithElems x0 x1) = MkInt8X2WithElems (complement x0) (complement x1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X2 Int8) where
  shiftL (MkInt8X2WithElems x0 x1) !i = MkInt8X2WithElems (shiftL x0 i) (shiftL x1 i)
  unsafeShiftL (MkInt8X2WithElems x0 x1) !i = MkInt8X2WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i)
  shiftR (MkInt8X2WithElems x0 x1) !i = MkInt8X2WithElems (shiftR x0 i) (shiftR x1 i)
  unsafeShiftR (MkInt8X2WithElems x0 x1) !i = MkInt8X2WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X2 Int8 where
  enumFromZero = MkInt8X2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Int8 where
  indexByteArraySIMD# ba i = MkInt8X2WithElems (I8# (GHC.Exts.indexInt8Array# ba i)) (I8# (GHC.Exts.indexInt8Array# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt8Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt8Array# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkInt8X2WithElems (I8# x0) (I8# x1) #)
  writeByteArraySIMD# mba i (MkInt8X2WithElems (I8# x0) (I8# x1)) s0 = case GHC.Exts.writeInt8Array# mba i x0 s0 of s1 -> GHC.Exts.writeInt8Array# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Int8 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt8OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt8OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkInt8X2WithElems (I8# x0) (I8# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt8X2WithElems (I8# x0) (I8# x1)) = IO (\s0 -> case GHC.Exts.writeInt8OffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeInt8OffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X2 Int16 = MkInt16X2WithElems !Int16 !Int16
instance PackX2 X2 Int16 where
  mkX2 = MkInt16X2WithElems
  unpackX2 (MkInt16X2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Int16 where
  broadcast !x = MkInt16X2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Int16 where
  selectF (MkBoolX2 !cond) (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Int16 i0, Pick Int16 i1) => UnaryShuffleT [i0, i1] X2 Int16 where
  unaryShuffle (MkInt16X2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkInt16X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Int16 i0, Pick Int16 i1) => BinaryShuffleT [i0, i1] X2 Int16 where
  binaryShuffle (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt16X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Int16 where
  eqF (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Int16 where
  ltF (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Int16) where
  type MinMaxIsCompatibleWithOrd (X2 Int16) = ()
  min (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (min x0 y0) (min x1 y1)
  max (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (max x0 y0) (max x1 y1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X2 Int16 where
  plusF (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (x0 + y0) (x1 + y1)
  minusF (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (x0 - y0) (x1 - y1)
  timesF (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (x0 * y0) (x1 * y1)
  negateF (MkInt16X2WithElems x0 x1) = MkInt16X2WithElems (- x0) (- x1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X2 Int16) where
  (MkInt16X2WithElems x0 x1) .&. (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (x0 .&. y0) (x1 .&. y1)
  (MkInt16X2WithElems x0 x1) .|. (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (x0 .|. y0) (x1 .|. y1)
  xor (MkInt16X2WithElems x0 x1) (MkInt16X2WithElems y0 y1) = MkInt16X2WithElems (xor x0 y0) (xor x1 y1)
  complement (MkInt16X2WithElems x0 x1) = MkInt16X2WithElems (complement x0) (complement x1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X2 Int16) where
  shiftL (MkInt16X2WithElems x0 x1) !i = MkInt16X2WithElems (shiftL x0 i) (shiftL x1 i)
  unsafeShiftL (MkInt16X2WithElems x0 x1) !i = MkInt16X2WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i)
  shiftR (MkInt16X2WithElems x0 x1) !i = MkInt16X2WithElems (shiftR x0 i) (shiftR x1 i)
  unsafeShiftR (MkInt16X2WithElems x0 x1) !i = MkInt16X2WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X2 Int16 where
  enumFromZero = MkInt16X2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Int16 where
  indexByteArraySIMD# ba i = MkInt16X2WithElems (I16# (GHC.Exts.indexInt16Array# ba i)) (I16# (GHC.Exts.indexInt16Array# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt16Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt16Array# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkInt16X2WithElems (I16# x0) (I16# x1) #)
  writeByteArraySIMD# mba i (MkInt16X2WithElems (I16# x0) (I16# x1)) s0 = case GHC.Exts.writeInt16Array# mba i x0 s0 of s1 -> GHC.Exts.writeInt16Array# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Int16 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt16OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt16OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkInt16X2WithElems (I16# x0) (I16# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt16X2WithElems (I16# x0) (I16# x1)) = IO (\s0 -> case GHC.Exts.writeInt16OffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeInt16OffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X2 Int32 = MkInt32X2WithElems !Int32 !Int32
instance PackX2 X2 Int32 where
  mkX2 = MkInt32X2WithElems
  unpackX2 (MkInt32X2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Int32 where
  broadcast !x = MkInt32X2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Int32 where
  selectF (MkBoolX2 !cond) (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Int32 i0, Pick Int32 i1) => UnaryShuffleT [i0, i1] X2 Int32 where
  unaryShuffle (MkInt32X2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkInt32X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Int32 i0, Pick Int32 i1) => BinaryShuffleT [i0, i1] X2 Int32 where
  binaryShuffle (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt32X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Int32 where
  eqF (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Int32 where
  ltF (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Int32) where
  type MinMaxIsCompatibleWithOrd (X2 Int32) = ()
  min (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (min x0 y0) (min x1 y1)
  max (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (max x0 y0) (max x1 y1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X2 Int32 where
  plusF (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (x0 + y0) (x1 + y1)
  minusF (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (x0 - y0) (x1 - y1)
  timesF (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (x0 * y0) (x1 * y1)
  negateF (MkInt32X2WithElems x0 x1) = MkInt32X2WithElems (- x0) (- x1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X2 Int32) where
  (MkInt32X2WithElems x0 x1) .&. (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (x0 .&. y0) (x1 .&. y1)
  (MkInt32X2WithElems x0 x1) .|. (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (x0 .|. y0) (x1 .|. y1)
  xor (MkInt32X2WithElems x0 x1) (MkInt32X2WithElems y0 y1) = MkInt32X2WithElems (xor x0 y0) (xor x1 y1)
  complement (MkInt32X2WithElems x0 x1) = MkInt32X2WithElems (complement x0) (complement x1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X2 Int32) where
  shiftL (MkInt32X2WithElems x0 x1) !i = MkInt32X2WithElems (shiftL x0 i) (shiftL x1 i)
  unsafeShiftL (MkInt32X2WithElems x0 x1) !i = MkInt32X2WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i)
  shiftR (MkInt32X2WithElems x0 x1) !i = MkInt32X2WithElems (shiftR x0 i) (shiftR x1 i)
  unsafeShiftR (MkInt32X2WithElems x0 x1) !i = MkInt32X2WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X2 Int32 where
  enumFromZero = MkInt32X2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Int32 where
  indexByteArraySIMD# ba i = MkInt32X2WithElems (I32# (GHC.Exts.indexInt32Array# ba i)) (I32# (GHC.Exts.indexInt32Array# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt32Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt32Array# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkInt32X2WithElems (I32# x0) (I32# x1) #)
  writeByteArraySIMD# mba i (MkInt32X2WithElems (I32# x0) (I32# x1)) s0 = case GHC.Exts.writeInt32Array# mba i x0 s0 of s1 -> GHC.Exts.writeInt32Array# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Int32 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt32OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt32OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkInt32X2WithElems (I32# x0) (I32# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt32X2WithElems (I32# x0) (I32# x1)) = IO (\s0 -> case GHC.Exts.writeInt32OffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeInt32OffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X2 Int64 = MkInt64X2WithElems !Int64 !Int64
instance PackX2 X2 Int64 where
  mkX2 = MkInt64X2WithElems
  unpackX2 (MkInt64X2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Int64 where
  broadcast !x = MkInt64X2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Int64 where
  selectF (MkBoolX2 !cond) (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Int64 i0, Pick Int64 i1) => UnaryShuffleT [i0, i1] X2 Int64 where
  unaryShuffle (MkInt64X2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkInt64X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Int64 i0, Pick Int64 i1) => BinaryShuffleT [i0, i1] X2 Int64 where
  binaryShuffle (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkInt64X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Int64 where
  eqF (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Int64 where
  ltF (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Int64) where
  type MinMaxIsCompatibleWithOrd (X2 Int64) = ()
  min (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (min x0 y0) (min x1 y1)
  max (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (max x0 y0) (max x1 y1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X2 Int64 where
  plusF (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (x0 + y0) (x1 + y1)
  minusF (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (x0 - y0) (x1 - y1)
  timesF (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (x0 * y0) (x1 * y1)
  negateF (MkInt64X2WithElems x0 x1) = MkInt64X2WithElems (- x0) (- x1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X2 Int64) where
  (MkInt64X2WithElems x0 x1) .&. (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (x0 .&. y0) (x1 .&. y1)
  (MkInt64X2WithElems x0 x1) .|. (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (x0 .|. y0) (x1 .|. y1)
  xor (MkInt64X2WithElems x0 x1) (MkInt64X2WithElems y0 y1) = MkInt64X2WithElems (xor x0 y0) (xor x1 y1)
  complement (MkInt64X2WithElems x0 x1) = MkInt64X2WithElems (complement x0) (complement x1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X2 Int64) where
  shiftL (MkInt64X2WithElems x0 x1) !i = MkInt64X2WithElems (shiftL x0 i) (shiftL x1 i)
  unsafeShiftL (MkInt64X2WithElems x0 x1) !i = MkInt64X2WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i)
  shiftR (MkInt64X2WithElems x0 x1) !i = MkInt64X2WithElems (shiftR x0 i) (shiftR x1 i)
  unsafeShiftR (MkInt64X2WithElems x0 x1) !i = MkInt64X2WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X2 Int64 where
  enumFromZero = MkInt64X2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Int64 where
  indexByteArraySIMD# ba i = MkInt64X2WithElems (I64# (GHC.Exts.indexInt64Array# ba i)) (I64# (GHC.Exts.indexInt64Array# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readInt64Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readInt64Array# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkInt64X2WithElems (I64# x0) (I64# x1) #)
  writeByteArraySIMD# mba i (MkInt64X2WithElems (I64# x0) (I64# x1)) s0 = case GHC.Exts.writeInt64Array# mba i x0 s0 of s1 -> GHC.Exts.writeInt64Array# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Int64 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readInt64OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readInt64OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkInt64X2WithElems (I64# x0) (I64# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkInt64X2WithElems (I64# x0) (I64# x1)) = IO (\s0 -> case GHC.Exts.writeInt64OffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeInt64OffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X2 Word8 = MkWord8X2WithElems !Word8 !Word8
instance PackX2 X2 Word8 where
  mkX2 = MkWord8X2WithElems
  unpackX2 (MkWord8X2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Word8 where
  broadcast !x = MkWord8X2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Word8 where
  selectF (MkBoolX2 !cond) (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Word8 i0, Pick Word8 i1) => UnaryShuffleT [i0, i1] X2 Word8 where
  unaryShuffle (MkWord8X2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkWord8X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Word8 i0, Pick Word8 i1) => BinaryShuffleT [i0, i1] X2 Word8 where
  binaryShuffle (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord8X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Word8 where
  eqF (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Word8 where
  ltF (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Word8) where
  type MinMaxIsCompatibleWithOrd (X2 Word8) = ()
  min (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (min x0 y0) (min x1 y1)
  max (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (max x0 y0) (max x1 y1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X2 Word8 where
  plusF (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (x0 + y0) (x1 + y1)
  minusF (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (x0 - y0) (x1 - y1)
  timesF (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (x0 * y0) (x1 * y1)
  negateF (MkWord8X2WithElems x0 x1) = MkWord8X2WithElems (- x0) (- x1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X2 Word8) where
  (MkWord8X2WithElems x0 x1) .&. (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (x0 .&. y0) (x1 .&. y1)
  (MkWord8X2WithElems x0 x1) .|. (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (x0 .|. y0) (x1 .|. y1)
  xor (MkWord8X2WithElems x0 x1) (MkWord8X2WithElems y0 y1) = MkWord8X2WithElems (xor x0 y0) (xor x1 y1)
  complement (MkWord8X2WithElems x0 x1) = MkWord8X2WithElems (complement x0) (complement x1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X2 Word8) where
  shiftL (MkWord8X2WithElems x0 x1) !i = MkWord8X2WithElems (shiftL x0 i) (shiftL x1 i)
  unsafeShiftL (MkWord8X2WithElems x0 x1) !i = MkWord8X2WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i)
  shiftR (MkWord8X2WithElems x0 x1) !i = MkWord8X2WithElems (shiftR x0 i) (shiftR x1 i)
  unsafeShiftR (MkWord8X2WithElems x0 x1) !i = MkWord8X2WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X2 Word8 where
  enumFromZero = MkWord8X2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Word8 where
  indexByteArraySIMD# ba i = MkWord8X2WithElems (W8# (GHC.Exts.indexWord8Array# ba i)) (W8# (GHC.Exts.indexWord8Array# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord8Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord8Array# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkWord8X2WithElems (W8# x0) (W8# x1) #)
  writeByteArraySIMD# mba i (MkWord8X2WithElems (W8# x0) (W8# x1)) s0 = case GHC.Exts.writeWord8Array# mba i x0 s0 of s1 -> GHC.Exts.writeWord8Array# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Word8 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord8OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord8OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkWord8X2WithElems (W8# x0) (W8# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord8X2WithElems (W8# x0) (W8# x1)) = IO (\s0 -> case GHC.Exts.writeWord8OffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeWord8OffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X2 Word16 = MkWord16X2WithElems !Word16 !Word16
instance PackX2 X2 Word16 where
  mkX2 = MkWord16X2WithElems
  unpackX2 (MkWord16X2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Word16 where
  broadcast !x = MkWord16X2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Word16 where
  selectF (MkBoolX2 !cond) (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Word16 i0, Pick Word16 i1) => UnaryShuffleT [i0, i1] X2 Word16 where
  unaryShuffle (MkWord16X2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkWord16X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Word16 i0, Pick Word16 i1) => BinaryShuffleT [i0, i1] X2 Word16 where
  binaryShuffle (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord16X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Word16 where
  eqF (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Word16 where
  ltF (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Word16) where
  type MinMaxIsCompatibleWithOrd (X2 Word16) = ()
  min (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (min x0 y0) (min x1 y1)
  max (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (max x0 y0) (max x1 y1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X2 Word16 where
  plusF (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (x0 + y0) (x1 + y1)
  minusF (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (x0 - y0) (x1 - y1)
  timesF (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (x0 * y0) (x1 * y1)
  negateF (MkWord16X2WithElems x0 x1) = MkWord16X2WithElems (- x0) (- x1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X2 Word16) where
  (MkWord16X2WithElems x0 x1) .&. (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (x0 .&. y0) (x1 .&. y1)
  (MkWord16X2WithElems x0 x1) .|. (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (x0 .|. y0) (x1 .|. y1)
  xor (MkWord16X2WithElems x0 x1) (MkWord16X2WithElems y0 y1) = MkWord16X2WithElems (xor x0 y0) (xor x1 y1)
  complement (MkWord16X2WithElems x0 x1) = MkWord16X2WithElems (complement x0) (complement x1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X2 Word16) where
  shiftL (MkWord16X2WithElems x0 x1) !i = MkWord16X2WithElems (shiftL x0 i) (shiftL x1 i)
  unsafeShiftL (MkWord16X2WithElems x0 x1) !i = MkWord16X2WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i)
  shiftR (MkWord16X2WithElems x0 x1) !i = MkWord16X2WithElems (shiftR x0 i) (shiftR x1 i)
  unsafeShiftR (MkWord16X2WithElems x0 x1) !i = MkWord16X2WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X2 Word16 where
  enumFromZero = MkWord16X2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Word16 where
  indexByteArraySIMD# ba i = MkWord16X2WithElems (W16# (GHC.Exts.indexWord16Array# ba i)) (W16# (GHC.Exts.indexWord16Array# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord16Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord16Array# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkWord16X2WithElems (W16# x0) (W16# x1) #)
  writeByteArraySIMD# mba i (MkWord16X2WithElems (W16# x0) (W16# x1)) s0 = case GHC.Exts.writeWord16Array# mba i x0 s0 of s1 -> GHC.Exts.writeWord16Array# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Word16 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord16OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord16OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkWord16X2WithElems (W16# x0) (W16# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord16X2WithElems (W16# x0) (W16# x1)) = IO (\s0 -> case GHC.Exts.writeWord16OffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeWord16OffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X2 Word32 = MkWord32X2WithElems !Word32 !Word32
instance PackX2 X2 Word32 where
  mkX2 = MkWord32X2WithElems
  unpackX2 (MkWord32X2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Word32 where
  broadcast !x = MkWord32X2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Word32 where
  selectF (MkBoolX2 !cond) (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Word32 i0, Pick Word32 i1) => UnaryShuffleT [i0, i1] X2 Word32 where
  unaryShuffle (MkWord32X2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkWord32X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Word32 i0, Pick Word32 i1) => BinaryShuffleT [i0, i1] X2 Word32 where
  binaryShuffle (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord32X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Word32 where
  eqF (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Word32 where
  ltF (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Word32) where
  type MinMaxIsCompatibleWithOrd (X2 Word32) = ()
  min (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (min x0 y0) (min x1 y1)
  max (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (max x0 y0) (max x1 y1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X2 Word32 where
  plusF (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (x0 + y0) (x1 + y1)
  minusF (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (x0 - y0) (x1 - y1)
  timesF (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (x0 * y0) (x1 * y1)
  negateF (MkWord32X2WithElems x0 x1) = MkWord32X2WithElems (- x0) (- x1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X2 Word32) where
  (MkWord32X2WithElems x0 x1) .&. (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (x0 .&. y0) (x1 .&. y1)
  (MkWord32X2WithElems x0 x1) .|. (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (x0 .|. y0) (x1 .|. y1)
  xor (MkWord32X2WithElems x0 x1) (MkWord32X2WithElems y0 y1) = MkWord32X2WithElems (xor x0 y0) (xor x1 y1)
  complement (MkWord32X2WithElems x0 x1) = MkWord32X2WithElems (complement x0) (complement x1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X2 Word32) where
  shiftL (MkWord32X2WithElems x0 x1) !i = MkWord32X2WithElems (shiftL x0 i) (shiftL x1 i)
  unsafeShiftL (MkWord32X2WithElems x0 x1) !i = MkWord32X2WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i)
  shiftR (MkWord32X2WithElems x0 x1) !i = MkWord32X2WithElems (shiftR x0 i) (shiftR x1 i)
  unsafeShiftR (MkWord32X2WithElems x0 x1) !i = MkWord32X2WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X2 Word32 where
  enumFromZero = MkWord32X2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Word32 where
  indexByteArraySIMD# ba i = MkWord32X2WithElems (W32# (GHC.Exts.indexWord32Array# ba i)) (W32# (GHC.Exts.indexWord32Array# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord32Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord32Array# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkWord32X2WithElems (W32# x0) (W32# x1) #)
  writeByteArraySIMD# mba i (MkWord32X2WithElems (W32# x0) (W32# x1)) s0 = case GHC.Exts.writeWord32Array# mba i x0 s0 of s1 -> GHC.Exts.writeWord32Array# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Word32 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord32OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord32OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkWord32X2WithElems (W32# x0) (W32# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord32X2WithElems (W32# x0) (W32# x1)) = IO (\s0 -> case GHC.Exts.writeWord32OffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeWord32OffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
data instance X2 Word64 = MkWord64X2WithElems !Word64 !Word64
instance PackX2 X2 Word64 where
  mkX2 = MkWord64X2WithElems
  unpackX2 (MkWord64X2WithElems x0 x1) = (x0, x1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Word64 where
  broadcast !x = MkWord64X2WithElems x x
  {-# INLINE broadcast #-}
instance SelectableF X2 Word64 where
  selectF (MkBoolX2 !cond) (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (if testBit cond 0 then x0 else y0) (if testBit cond 1 then x1 else y1)
instance (i0 < 2, i1 < 2, Pick Word64 i0, Pick Word64 i1) => UnaryShuffleT [i0, i1] X2 Word64 where
  unaryShuffle (MkWord64X2WithElems x0 x1) = let { sources = \case { 0 -> x0; _ -> x1 } } in MkWord64X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4, Pick Word64 i0, Pick Word64 i1) => BinaryShuffleT [i0, i1] X2 Word64 where
  binaryShuffle (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems x2 x3) = let { sources = \case { 0 -> x0; 1 -> x1; 2 -> x2; _ -> x3 } } in MkWord64X2WithElems (pick @_ @i0 sources) (pick @_ @i1 sources)
  {-# INLINE binaryShuffle #-}
instance EquatableF X2 Word64 where
  eqF (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = mkX2 (x0 == y0) (x1 == y1)
  {-# INLINE eqF #-}
instance OrderedF X2 Word64 where
  ltF (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = mkX2 (x0 < y0) (x1 < y1)
  leF (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = mkX2 (x0 <= y0) (x1 <= y1)
  gtF (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = mkX2 (x0 > y0) (x1 > y1)
  geF (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = mkX2 (x0 >= y0) (x1 >= y1)
  {-# INLINE ltF #-}
  {-# INLINE leF #-}
  {-# INLINE gtF #-}
  {-# INLINE geF #-}
instance MinMax (X2 Word64) where
  type MinMaxIsCompatibleWithOrd (X2 Word64) = ()
  min (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (min x0 y0) (min x1 y1)
  max (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (max x0 y0) (max x1 y1)
  minimumNumber = min
  maximumNumber = max
  {-# INLINE min #-}
  {-# INLINE max #-}
  {-# INLINE minimumNumber #-}
  {-# INLINE maximumNumber #-}
instance NumF X2 Word64 where
  plusF (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (x0 + y0) (x1 + y1)
  minusF (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (x0 - y0) (x1 - y1)
  timesF (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (x0 * y0) (x1 * y1)
  negateF (MkWord64X2WithElems x0 x1) = MkWord64X2WithElems (- x0) (- x1)
  {-# INLINE plusF #-}
  {-# INLINE minusF #-}
  {-# INLINE timesF #-}
  {-# INLINE negateF #-}
instance Boolean (X2 Word64) where
  (MkWord64X2WithElems x0 x1) .&. (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (x0 .&. y0) (x1 .&. y1)
  (MkWord64X2WithElems x0 x1) .|. (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (x0 .|. y0) (x1 .|. y1)
  xor (MkWord64X2WithElems x0 x1) (MkWord64X2WithElems y0 y1) = MkWord64X2WithElems (xor x0 y0) (xor x1 y1)
  complement (MkWord64X2WithElems x0 x1) = MkWord64X2WithElems (complement x0) (complement x1)
  {-# INLINE (.&.) #-}
  {-# INLINE (.|.) #-}
  {-# INLINE xor #-}
  {-# INLINE complement #-}
instance BitShift (X2 Word64) where
  shiftL (MkWord64X2WithElems x0 x1) !i = MkWord64X2WithElems (shiftL x0 i) (shiftL x1 i)
  unsafeShiftL (MkWord64X2WithElems x0 x1) !i = MkWord64X2WithElems (unsafeShiftL x0 i) (unsafeShiftL x1 i)
  shiftR (MkWord64X2WithElems x0 x1) !i = MkWord64X2WithElems (shiftR x0 i) (shiftR x1 i)
  unsafeShiftR (MkWord64X2WithElems x0 x1) !i = MkWord64X2WithElems (unsafeShiftR x0 i) (unsafeShiftR x1 i)
  {-# INLINE shiftL #-}
  {-# INLINE unsafeShiftL #-}
  {-# INLINE shiftR #-}
  {-# INLINE unsafeShiftR #-}
instance EnumFromZero_ X2 Word64 where
  enumFromZero = MkWord64X2WithElems 0 1
  -- {-# INLINE enumFromZero #-}
instance MultiPrim X2 Word64 where
  indexByteArraySIMD# ba i = MkWord64X2WithElems (W64# (GHC.Exts.indexWord64Array# ba i)) (W64# (GHC.Exts.indexWord64Array# ba (i +# 1#)))
  readByteArraySIMD# mba i s0 = case GHC.Exts.readWord64Array# mba i s0 of (# s1, x0 #) -> case GHC.Exts.readWord64Array# mba (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkWord64X2WithElems (W64# x0) (W64# x1) #)
  writeByteArraySIMD# mba i (MkWord64X2WithElems (W64# x0) (W64# x1)) s0 = case GHC.Exts.writeWord64Array# mba i x0 s0 of s1 -> GHC.Exts.writeWord64Array# mba (i +# 1#) x1 s1
  {-# INLINE indexByteArraySIMD# #-}
  {-# INLINE readByteArraySIMD# #-}
  {-# INLINE writeByteArraySIMD# #-}
instance MultiStorable X2 Word64 where
  peekElemOffSIMD (Ptr addr) (I# i) = IO (\s0 -> case GHC.Exts.readWord64OffAddr# addr i s0 of (# s1, x0 #) -> case GHC.Exts.readWord64OffAddr# addr (i +# 1#) s1 of (# s2, x1 #) -> (# s2, MkWord64X2WithElems (W64# x0) (W64# x1) #))
  pokeElemOffSIMD (Ptr addr) (I# i) (MkWord64X2WithElems (W64# x0) (W64# x1)) = IO (\s0 -> case GHC.Exts.writeWord64OffAddr# addr i x0 s0 of s1 -> (# GHC.Exts.writeWord64OffAddr# addr (i +# 1#) x1 s1, () #))
  {-# INLINE peekElemOffSIMD #-}
  {-# INLINE pokeElemOffSIMD #-}
newtype instance X2 (Sum a) = MkSumX2 (X2 a)
instance PackX2 X2 a => PackX2 X2 (Sum a) where
  mkX2 = coerce (mkX2 @X2 @a)
  unpackX2 = coerce (unpackX2 @X2 @a)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (Sum a) where
  broadcast = coerce (broadcast @X2 @a)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (Sum a) where
  selectF = coerce (selectF @X2 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (Sum a) where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (Sum a) where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X2 (Product a) = MkProductX2 (X2 a)
instance PackX2 X2 a => PackX2 X2 (Product a) where
  mkX2 = coerce (mkX2 @X2 @a)
  unpackX2 = coerce (unpackX2 @X2 @a)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (Product a) where
  broadcast = coerce (broadcast @X2 @a)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (Product a) where
  selectF = coerce (selectF @X2 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (Product a) where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (Product a) where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X2 (Min a) = MkMinX2 (X2 a)
instance PackX2 X2 a => PackX2 X2 (Min a) where
  mkX2 = coerce (mkX2 @X2 @a)
  unpackX2 = coerce (unpackX2 @X2 @a)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (Min a) where
  broadcast = coerce (broadcast @X2 @a)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (Min a) where
  selectF = coerce (selectF @X2 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (Min a) where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (Min a) where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X2 (Max a) = MkMaxX2 (X2 a)
instance PackX2 X2 a => PackX2 X2 (Max a) where
  mkX2 = coerce (mkX2 @X2 @a)
  unpackX2 = coerce (unpackX2 @X2 @a)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (Max a) where
  broadcast = coerce (broadcast @X2 @a)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (Max a) where
  selectF = coerce (selectF @X2 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (Max a) where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (Max a) where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X2 (IEEEMin a) = MkIEEEMinX2 (X2 a)
instance PackX2 X2 a => PackX2 X2 (IEEEMin a) where
  mkX2 = coerce (mkX2 @X2 @a)
  unpackX2 = coerce (unpackX2 @X2 @a)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (IEEEMin a) where
  broadcast = coerce (broadcast @X2 @a)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (IEEEMin a) where
  selectF = coerce (selectF @X2 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (IEEEMin a) where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (IEEEMin a) where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X2 (IEEEMax a) = MkIEEEMaxX2 (X2 a)
instance PackX2 X2 a => PackX2 X2 (IEEEMax a) where
  mkX2 = coerce (mkX2 @X2 @a)
  unpackX2 = coerce (unpackX2 @X2 @a)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (IEEEMax a) where
  broadcast = coerce (broadcast @X2 @a)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (IEEEMax a) where
  selectF = coerce (selectF @X2 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (IEEEMax a) where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (IEEEMax a) where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X2 (MinimumNumber a) = MkMinimumNumberX2 (X2 a)
instance PackX2 X2 a => PackX2 X2 (MinimumNumber a) where
  mkX2 = coerce (mkX2 @X2 @a)
  unpackX2 = coerce (unpackX2 @X2 @a)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (MinimumNumber a) where
  broadcast = coerce (broadcast @X2 @a)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (MinimumNumber a) where
  selectF = coerce (selectF @X2 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (MinimumNumber a) where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (MinimumNumber a) where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X2 (MaximumNumber a) = MkMaximumNumberX2 (X2 a)
instance PackX2 X2 a => PackX2 X2 (MaximumNumber a) where
  mkX2 = coerce (mkX2 @X2 @a)
  unpackX2 = coerce (unpackX2 @X2 @a)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (MaximumNumber a) where
  broadcast = coerce (broadcast @X2 @a)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (MaximumNumber a) where
  selectF = coerce (selectF @X2 @a)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (MaximumNumber a) where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @a)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (MaximumNumber a) where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @a)
  {-# INLINE binaryShuffle #-}
newtype instance X2 All = MkAllX2 (X2 Bool)
instance PackX2 X2 Bool => PackX2 X2 All where
  mkX2 = coerce (mkX2 @X2 @Bool)
  unpackX2 = coerce (unpackX2 @X2 @Bool)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Bool => Broadcast X2 All where
  broadcast = coerce (broadcast @X2 @Bool)
  {-# INLINE broadcast #-}
instance SelectableF X2 Bool => SelectableF X2 All where
  selectF = coerce (selectF @X2 @Bool)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 Bool => UnaryShuffleT indices X2 All where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @Bool)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 Bool => BinaryShuffleT indices X2 All where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @Bool)
  {-# INLINE binaryShuffle #-}
newtype instance X2 Any = MkAnyX2 (X2 Bool)
instance PackX2 X2 Bool => PackX2 X2 Any where
  mkX2 = coerce (mkX2 @X2 @Bool)
  unpackX2 = coerce (unpackX2 @X2 @Bool)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 Bool => Broadcast X2 Any where
  broadcast = coerce (broadcast @X2 @Bool)
  {-# INLINE broadcast #-}
instance SelectableF X2 Bool => SelectableF X2 Any where
  selectF = coerce (selectF @X2 @Bool)
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 Bool => UnaryShuffleT indices X2 Any where
  unaryShuffle = coerce (unaryShuffle @indices @X2 @Bool)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 Bool => BinaryShuffleT indices X2 Any where
  binaryShuffle = coerce (binaryShuffle @indices @X2 @Bool)
  {-# INLINE binaryShuffle #-}
instance (Num a, NumF X2 a) => Semigroup (X2 (Sum a)) where
  (<>) = coerce ((+) @(X2 a))
  {-# INLINE (<>) #-}
instance (Num a, NumF X2 a) => Monoid (X2 (Sum a)) where
  mempty = MkSumX2 (fromIntegerF 0)
  {-# INLINE mempty #-}
instance (Num a, NumF X2 a) => Semigroup (X2 (Product a)) where
  (<>) = coerce ((*) @(X2 a))
  {-# INLINE (<>) #-}
instance (Num a, NumF X2 a) => Monoid (X2 (Product a)) where
  mempty = MkProductX2 (fromIntegerF 1)
  {-# INLINE mempty #-}
instance (MinMax (X2 a), MinMaxIsCompatibleWithOrd a) => Semigroup (X2 (Min a)) where
  (<>) = coerce (min @(X2 a))
  {-# INLINE (<>) #-}
instance (Bounded a, MinMax (X2 a), MinMaxIsCompatibleWithOrd a, Broadcast X2 a) => Monoid (X2 (Min a)) where
  mempty = MkMinX2 (broadcast maxBound)
  {-# INLINE mempty #-}
instance (MinMax (X2 a), MinMaxIsCompatibleWithOrd a) => Semigroup (X2 (Max a)) where
  (<>) = coerce (max @(X2 a))
  {-# INLINE (<>) #-}
instance (Bounded a, MinMax (X2 a), MinMaxIsCompatibleWithOrd a, Broadcast X2 a) => Monoid (X2 (Max a)) where
  mempty = MkMaxX2 (broadcast minBound)
  {-# INLINE mempty #-}
instance MinMax (X2 a) => Semigroup (X2 (IEEEMin a)) where
  (<>) = coerce (min @(X2 a))
  {-# INLINE (<>) #-}
instance MinMax (X2 a) => Semigroup (X2 (IEEEMax a)) where
  (<>) = coerce (max @(X2 a))
  {-# INLINE (<>) #-}
instance MinMax (X2 a) => Semigroup (X2 (MinimumNumber a)) where
  (<>) = coerce (minimumNumber @(X2 a))
  {-# INLINE (<>) #-}
instance MinMax (X2 a) => Semigroup (X2 (MaximumNumber a)) where
  (<>) = coerce (maximumNumber @(X2 a))
  {-# INLINE (<>) #-}
instance Semigroup (X2 All) where
  (<>) = coerce ((B..&.) @(X2 Bool))
  {-# INLINE (<>) #-}
instance Monoid (X2 All) where
  mempty = MkAllX2 (broadcast True)
  {-# INLINE mempty #-}
instance Semigroup (X2 Any) where
  (<>) = coerce ((B..|.) @(X2 Bool))
  {-# INLINE (<>) #-}
instance Monoid (X2 Any) where
  mempty = MkAnyX2 (broadcast False)
  {-# INLINE mempty #-}
data instance X2 (Complex a) = MkComplexX2 !(X2 a) !(X2 a)
instance PackX2 X2 a => PackX2 X2 (Complex a) where
  mkX2 (x0 :+ y0) (x1 :+ y1) = MkComplexX2 (mkX2 x0 x1) (mkX2 y0 y1)
  unpackX2 (MkComplexX2 s t) = case unpackX2 s of (x0, x1) -> case unpackX2 t of (y0, y1) -> (x0 :+ y0, x1 :+ y1)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 a => Broadcast X2 (Complex a) where
  broadcast (x :+ y) = MkComplexX2 (broadcast x) (broadcast y)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (Complex a) where
  selectF !cond (MkComplexX2 x y) (MkComplexX2 x' y') = MkComplexX2 (selectF cond x x') (selectF cond y y')
  {-# INLINE selectF #-}
instance UnaryShuffleT indices X2 a => UnaryShuffleT indices X2 (Complex a) where
  unaryShuffle (MkComplexX2 x y) = MkComplexX2 (unaryShuffle @indices x) (unaryShuffle @indices y)
  {-# INLINE unaryShuffle #-}
instance BinaryShuffleT indices X2 a => BinaryShuffleT indices X2 (Complex a) where
  binaryShuffle (MkComplexX2 x y) (MkComplexX2 u v) = MkComplexX2 (binaryShuffle @indices x u) (binaryShuffle @indices y v)
  {-# INLINE binaryShuffle #-}
data instance X2 (Maybe a) = MkMaybeX2 !(X2 Bool) !(X2 a)
instance (Default a, PackX2 X2 a) => PackX2 X2 (Maybe a) where
  mkX2 x0 x1 = MkMaybeX2 (mkX2 (isJust x0) (isJust x1)) (mkX2 (fromMaybe def x0) (fromMaybe def x1))
  unpackX2 (MkMaybeX2 x y) = case unpackX2 x of (x0, x1) -> case unpackX2 y of (y0, y1) -> (if x0 then Just y0 else Nothing, if x1 then Just y1 else Nothing)
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance (Default a, Broadcast X2 a) => Broadcast X2 (Maybe a) where
  broadcast (Just x) = MkMaybeX2 (broadcast True) (broadcast x)
  broadcast Nothing = MkMaybeX2 (broadcast False) (broadcast def)
  {-# INLINE broadcast #-}
instance SelectableF X2 a => SelectableF X2 (Maybe a) where
  selectF !cond (MkMaybeX2 x y) (MkMaybeX2 x' y') = MkMaybeX2 (selectF cond x x') (selectF cond y y')
  {-# INLINE selectF #-}
instance (UnaryShuffleT indices X2 Bool, UnaryShuffleT indices X2 a) => UnaryShuffleT indices X2 (Maybe a) where
  unaryShuffle (MkMaybeX2 x y) = MkMaybeX2 (unaryShuffle @indices x) (unaryShuffle @indices y)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X2 Bool, BinaryShuffleT indices X2 a) => BinaryShuffleT indices X2 (Maybe a) where
  binaryShuffle (MkMaybeX2 x y) (MkMaybeX2 u v) = MkMaybeX2 (binaryShuffle @indices x u) (binaryShuffle @indices y v)
  {-# INLINE binaryShuffle #-}
data instance X2 () = MkUnitX2
instance PackX2 X2 () where
  mkX2 _ _ = MkUnitX2
  unpackX2 MkUnitX2 = ((), ())
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance Broadcast X2 () where
  broadcast _ = MkUnitX2
  {-# INLINE broadcast #-}
instance SelectableF X2 () where
  selectF _ _ _ = MkUnitX2
  {-# INLINE selectF #-}
instance EquatableF X2 () where
  eqF _ _ = broadcast True
  neF _ _ = broadcast False
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (i0 < 2, i1 < 2) => UnaryShuffleT '[i0, i1] X2 () where
  unaryShuffle _ = MkUnitX2
  {-# INLINE unaryShuffle #-}
instance (i0 < 4, i1 < 4) => BinaryShuffleT '[i0, i1] X2 () where
  binaryShuffle _ _ = MkUnitX2
  {-# INLINE binaryShuffle #-}
instance Semigroup (X2()) where
  _ <> _ = MkUnitX2
  {-# INLINE (<>) #-}
instance Monoid (X2()) where
  mempty = MkUnitX2
  {-# INLINE mempty #-}
data instance X2 (a0, a1) = MkTuple2X2 !(X2 a0) !(X2 a1)
instance (PackX2 X2 a0, PackX2 X2 a1) => PackX2 X2 (a0, a1) where
  mkX2 (x0_0, x0_1) (x1_0, x1_1) = MkTuple2X2 (mkX2 x0_0 x1_0) (mkX2 x0_1 x1_1)
  unpackX2 (MkTuple2X2 v0 v1) = case unpackX2 v0 of (x0_0, x1_0) -> case unpackX2 v1 of (x0_1, x1_1) -> ((x0_0, x0_1), (x1_0, x1_1))
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance (Broadcast X2 a0, Broadcast X2 a1) => Broadcast X2 (a0, a1) where
  broadcast (x0, x1) = MkTuple2X2 (broadcast x0) (broadcast x1)
  {-# INLINE broadcast #-}
instance (SelectableF X2 a0, SelectableF X2 a1) => SelectableF X2 (a0, a1) where
  selectF !cond (MkTuple2X2 x0 x1) (MkTuple2X2 y0 y1) = MkTuple2X2 (selectF cond x0 y0) (selectF cond x1 y1)
  {-# INLINE selectF #-}
instance (EquatableF X2 a0, EquatableF X2 a1) => EquatableF X2 (a0, a1) where
  eqF (MkTuple2X2 x0 x1) (MkTuple2X2 y0 y1) = eqF x0 y0 B..&. eqF x1 y1
  neF (MkTuple2X2 x0 x1) (MkTuple2X2 y0 y1) = neF x0 y0 B..|. neF x1 y1
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X2 a0, UnaryShuffleT indices X2 a1) => UnaryShuffleT indices X2 (a0, a1) where
  unaryShuffle (MkTuple2X2 x0 x1) = MkTuple2X2 (unaryShuffle @indices x0) (unaryShuffle @indices x1)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X2 a0, BinaryShuffleT indices X2 a1) => BinaryShuffleT indices X2 (a0, a1) where
  binaryShuffle (MkTuple2X2 x0 x1) (MkTuple2X2 y0 y1) = MkTuple2X2 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X2 a0), Semigroup (X2 a1)) => Semigroup (X2 (a0, a1)) where
  MkTuple2X2 x0 x1 <> MkTuple2X2 y0 y1 = MkTuple2X2 (x0 <> y0) (x1 <> y1)
  {-# INLINE (<>) #-}
instance (Monoid (X2 a0), Monoid (X2 a1)) => Monoid (X2 (a0, a1)) where
  mempty = MkTuple2X2 mempty mempty
  {-# INLINE mempty #-}
data instance X2 (a0, a1, a2) = MkTuple3X2 !(X2 a0) !(X2 a1) !(X2 a2)
instance (PackX2 X2 a0, PackX2 X2 a1, PackX2 X2 a2) => PackX2 X2 (a0, a1, a2) where
  mkX2 (x0_0, x0_1, x0_2) (x1_0, x1_1, x1_2) = MkTuple3X2 (mkX2 x0_0 x1_0) (mkX2 x0_1 x1_1) (mkX2 x0_2 x1_2)
  unpackX2 (MkTuple3X2 v0 v1 v2) = case unpackX2 v0 of (x0_0, x1_0) -> case unpackX2 v1 of (x0_1, x1_1) -> case unpackX2 v2 of (x0_2, x1_2) -> ((x0_0, x0_1, x0_2), (x1_0, x1_1, x1_2))
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance (Broadcast X2 a0, Broadcast X2 a1, Broadcast X2 a2) => Broadcast X2 (a0, a1, a2) where
  broadcast (x0, x1, x2) = MkTuple3X2 (broadcast x0) (broadcast x1) (broadcast x2)
  {-# INLINE broadcast #-}
instance (SelectableF X2 a0, SelectableF X2 a1, SelectableF X2 a2) => SelectableF X2 (a0, a1, a2) where
  selectF !cond (MkTuple3X2 x0 x1 x2) (MkTuple3X2 y0 y1 y2) = MkTuple3X2 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2)
  {-# INLINE selectF #-}
instance (EquatableF X2 a0, EquatableF X2 a1, EquatableF X2 a2) => EquatableF X2 (a0, a1, a2) where
  eqF (MkTuple3X2 x0 x1 x2) (MkTuple3X2 y0 y1 y2) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2
  neF (MkTuple3X2 x0 x1 x2) (MkTuple3X2 y0 y1 y2) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X2 a0, UnaryShuffleT indices X2 a1, UnaryShuffleT indices X2 a2) => UnaryShuffleT indices X2 (a0, a1, a2) where
  unaryShuffle (MkTuple3X2 x0 x1 x2) = MkTuple3X2 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X2 a0, BinaryShuffleT indices X2 a1, BinaryShuffleT indices X2 a2) => BinaryShuffleT indices X2 (a0, a1, a2) where
  binaryShuffle (MkTuple3X2 x0 x1 x2) (MkTuple3X2 y0 y1 y2) = MkTuple3X2 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X2 a0), Semigroup (X2 a1), Semigroup (X2 a2)) => Semigroup (X2 (a0, a1, a2)) where
  MkTuple3X2 x0 x1 x2 <> MkTuple3X2 y0 y1 y2 = MkTuple3X2 (x0 <> y0) (x1 <> y1) (x2 <> y2)
  {-# INLINE (<>) #-}
instance (Monoid (X2 a0), Monoid (X2 a1), Monoid (X2 a2)) => Monoid (X2 (a0, a1, a2)) where
  mempty = MkTuple3X2 mempty mempty mempty
  {-# INLINE mempty #-}
data instance X2 (a0, a1, a2, a3) = MkTuple4X2 !(X2 a0) !(X2 a1) !(X2 a2) !(X2 a3)
instance (PackX2 X2 a0, PackX2 X2 a1, PackX2 X2 a2, PackX2 X2 a3) => PackX2 X2 (a0, a1, a2, a3) where
  mkX2 (x0_0, x0_1, x0_2, x0_3) (x1_0, x1_1, x1_2, x1_3) = MkTuple4X2 (mkX2 x0_0 x1_0) (mkX2 x0_1 x1_1) (mkX2 x0_2 x1_2) (mkX2 x0_3 x1_3)
  unpackX2 (MkTuple4X2 v0 v1 v2 v3) = case unpackX2 v0 of (x0_0, x1_0) -> case unpackX2 v1 of (x0_1, x1_1) -> case unpackX2 v2 of (x0_2, x1_2) -> case unpackX2 v3 of (x0_3, x1_3) -> ((x0_0, x0_1, x0_2, x0_3), (x1_0, x1_1, x1_2, x1_3))
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance (Broadcast X2 a0, Broadcast X2 a1, Broadcast X2 a2, Broadcast X2 a3) => Broadcast X2 (a0, a1, a2, a3) where
  broadcast (x0, x1, x2, x3) = MkTuple4X2 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3)
  {-# INLINE broadcast #-}
instance (SelectableF X2 a0, SelectableF X2 a1, SelectableF X2 a2, SelectableF X2 a3) => SelectableF X2 (a0, a1, a2, a3) where
  selectF !cond (MkTuple4X2 x0 x1 x2 x3) (MkTuple4X2 y0 y1 y2 y3) = MkTuple4X2 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3)
  {-# INLINE selectF #-}
instance (EquatableF X2 a0, EquatableF X2 a1, EquatableF X2 a2, EquatableF X2 a3) => EquatableF X2 (a0, a1, a2, a3) where
  eqF (MkTuple4X2 x0 x1 x2 x3) (MkTuple4X2 y0 y1 y2 y3) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3
  neF (MkTuple4X2 x0 x1 x2 x3) (MkTuple4X2 y0 y1 y2 y3) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X2 a0, UnaryShuffleT indices X2 a1, UnaryShuffleT indices X2 a2, UnaryShuffleT indices X2 a3) => UnaryShuffleT indices X2 (a0, a1, a2, a3) where
  unaryShuffle (MkTuple4X2 x0 x1 x2 x3) = MkTuple4X2 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X2 a0, BinaryShuffleT indices X2 a1, BinaryShuffleT indices X2 a2, BinaryShuffleT indices X2 a3) => BinaryShuffleT indices X2 (a0, a1, a2, a3) where
  binaryShuffle (MkTuple4X2 x0 x1 x2 x3) (MkTuple4X2 y0 y1 y2 y3) = MkTuple4X2 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X2 a0), Semigroup (X2 a1), Semigroup (X2 a2), Semigroup (X2 a3)) => Semigroup (X2 (a0, a1, a2, a3)) where
  MkTuple4X2 x0 x1 x2 x3 <> MkTuple4X2 y0 y1 y2 y3 = MkTuple4X2 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3)
  {-# INLINE (<>) #-}
instance (Monoid (X2 a0), Monoid (X2 a1), Monoid (X2 a2), Monoid (X2 a3)) => Monoid (X2 (a0, a1, a2, a3)) where
  mempty = MkTuple4X2 mempty mempty mempty mempty
  {-# INLINE mempty #-}
data instance X2 (a0, a1, a2, a3, a4) = MkTuple5X2 !(X2 a0) !(X2 a1) !(X2 a2) !(X2 a3) !(X2 a4)
instance (PackX2 X2 a0, PackX2 X2 a1, PackX2 X2 a2, PackX2 X2 a3, PackX2 X2 a4) => PackX2 X2 (a0, a1, a2, a3, a4) where
  mkX2 (x0_0, x0_1, x0_2, x0_3, x0_4) (x1_0, x1_1, x1_2, x1_3, x1_4) = MkTuple5X2 (mkX2 x0_0 x1_0) (mkX2 x0_1 x1_1) (mkX2 x0_2 x1_2) (mkX2 x0_3 x1_3) (mkX2 x0_4 x1_4)
  unpackX2 (MkTuple5X2 v0 v1 v2 v3 v4) = case unpackX2 v0 of (x0_0, x1_0) -> case unpackX2 v1 of (x0_1, x1_1) -> case unpackX2 v2 of (x0_2, x1_2) -> case unpackX2 v3 of (x0_3, x1_3) -> case unpackX2 v4 of (x0_4, x1_4) -> ((x0_0, x0_1, x0_2, x0_3, x0_4), (x1_0, x1_1, x1_2, x1_3, x1_4))
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance (Broadcast X2 a0, Broadcast X2 a1, Broadcast X2 a2, Broadcast X2 a3, Broadcast X2 a4) => Broadcast X2 (a0, a1, a2, a3, a4) where
  broadcast (x0, x1, x2, x3, x4) = MkTuple5X2 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3) (broadcast x4)
  {-# INLINE broadcast #-}
instance (SelectableF X2 a0, SelectableF X2 a1, SelectableF X2 a2, SelectableF X2 a3, SelectableF X2 a4) => SelectableF X2 (a0, a1, a2, a3, a4) where
  selectF !cond (MkTuple5X2 x0 x1 x2 x3 x4) (MkTuple5X2 y0 y1 y2 y3 y4) = MkTuple5X2 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3) (selectF cond x4 y4)
  {-# INLINE selectF #-}
instance (EquatableF X2 a0, EquatableF X2 a1, EquatableF X2 a2, EquatableF X2 a3, EquatableF X2 a4) => EquatableF X2 (a0, a1, a2, a3, a4) where
  eqF (MkTuple5X2 x0 x1 x2 x3 x4) (MkTuple5X2 y0 y1 y2 y3 y4) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3 B..&. eqF x4 y4
  neF (MkTuple5X2 x0 x1 x2 x3 x4) (MkTuple5X2 y0 y1 y2 y3 y4) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3 B..|. neF x4 y4
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X2 a0, UnaryShuffleT indices X2 a1, UnaryShuffleT indices X2 a2, UnaryShuffleT indices X2 a3, UnaryShuffleT indices X2 a4) => UnaryShuffleT indices X2 (a0, a1, a2, a3, a4) where
  unaryShuffle (MkTuple5X2 x0 x1 x2 x3 x4) = MkTuple5X2 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3) (unaryShuffle @indices x4)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X2 a0, BinaryShuffleT indices X2 a1, BinaryShuffleT indices X2 a2, BinaryShuffleT indices X2 a3, BinaryShuffleT indices X2 a4) => BinaryShuffleT indices X2 (a0, a1, a2, a3, a4) where
  binaryShuffle (MkTuple5X2 x0 x1 x2 x3 x4) (MkTuple5X2 y0 y1 y2 y3 y4) = MkTuple5X2 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3) (binaryShuffle @indices x4 y4)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X2 a0), Semigroup (X2 a1), Semigroup (X2 a2), Semigroup (X2 a3), Semigroup (X2 a4)) => Semigroup (X2 (a0, a1, a2, a3, a4)) where
  MkTuple5X2 x0 x1 x2 x3 x4 <> MkTuple5X2 y0 y1 y2 y3 y4 = MkTuple5X2 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3) (x4 <> y4)
  {-# INLINE (<>) #-}
instance (Monoid (X2 a0), Monoid (X2 a1), Monoid (X2 a2), Monoid (X2 a3), Monoid (X2 a4)) => Monoid (X2 (a0, a1, a2, a3, a4)) where
  mempty = MkTuple5X2 mempty mempty mempty mempty mempty
  {-# INLINE mempty #-}
data instance X2 (a0, a1, a2, a3, a4, a5) = MkTuple6X2 !(X2 a0) !(X2 a1) !(X2 a2) !(X2 a3) !(X2 a4) !(X2 a5)
instance (PackX2 X2 a0, PackX2 X2 a1, PackX2 X2 a2, PackX2 X2 a3, PackX2 X2 a4, PackX2 X2 a5) => PackX2 X2 (a0, a1, a2, a3, a4, a5) where
  mkX2 (x0_0, x0_1, x0_2, x0_3, x0_4, x0_5) (x1_0, x1_1, x1_2, x1_3, x1_4, x1_5) = MkTuple6X2 (mkX2 x0_0 x1_0) (mkX2 x0_1 x1_1) (mkX2 x0_2 x1_2) (mkX2 x0_3 x1_3) (mkX2 x0_4 x1_4) (mkX2 x0_5 x1_5)
  unpackX2 (MkTuple6X2 v0 v1 v2 v3 v4 v5) = case unpackX2 v0 of (x0_0, x1_0) -> case unpackX2 v1 of (x0_1, x1_1) -> case unpackX2 v2 of (x0_2, x1_2) -> case unpackX2 v3 of (x0_3, x1_3) -> case unpackX2 v4 of (x0_4, x1_4) -> case unpackX2 v5 of (x0_5, x1_5) -> ((x0_0, x0_1, x0_2, x0_3, x0_4, x0_5), (x1_0, x1_1, x1_2, x1_3, x1_4, x1_5))
  {-# INLINE mkX2 #-}
  {-# INLINE unpackX2 #-}
instance (Broadcast X2 a0, Broadcast X2 a1, Broadcast X2 a2, Broadcast X2 a3, Broadcast X2 a4, Broadcast X2 a5) => Broadcast X2 (a0, a1, a2, a3, a4, a5) where
  broadcast (x0, x1, x2, x3, x4, x5) = MkTuple6X2 (broadcast x0) (broadcast x1) (broadcast x2) (broadcast x3) (broadcast x4) (broadcast x5)
  {-# INLINE broadcast #-}
instance (SelectableF X2 a0, SelectableF X2 a1, SelectableF X2 a2, SelectableF X2 a3, SelectableF X2 a4, SelectableF X2 a5) => SelectableF X2 (a0, a1, a2, a3, a4, a5) where
  selectF !cond (MkTuple6X2 x0 x1 x2 x3 x4 x5) (MkTuple6X2 y0 y1 y2 y3 y4 y5) = MkTuple6X2 (selectF cond x0 y0) (selectF cond x1 y1) (selectF cond x2 y2) (selectF cond x3 y3) (selectF cond x4 y4) (selectF cond x5 y5)
  {-# INLINE selectF #-}
instance (EquatableF X2 a0, EquatableF X2 a1, EquatableF X2 a2, EquatableF X2 a3, EquatableF X2 a4, EquatableF X2 a5) => EquatableF X2 (a0, a1, a2, a3, a4, a5) where
  eqF (MkTuple6X2 x0 x1 x2 x3 x4 x5) (MkTuple6X2 y0 y1 y2 y3 y4 y5) = eqF x0 y0 B..&. eqF x1 y1 B..&. eqF x2 y2 B..&. eqF x3 y3 B..&. eqF x4 y4 B..&. eqF x5 y5
  neF (MkTuple6X2 x0 x1 x2 x3 x4 x5) (MkTuple6X2 y0 y1 y2 y3 y4 y5) = neF x0 y0 B..|. neF x1 y1 B..|. neF x2 y2 B..|. neF x3 y3 B..|. neF x4 y4 B..|. neF x5 y5
  {-# INLINE eqF #-}
  {-# INLINE neF #-}
instance (UnaryShuffleT indices X2 a0, UnaryShuffleT indices X2 a1, UnaryShuffleT indices X2 a2, UnaryShuffleT indices X2 a3, UnaryShuffleT indices X2 a4, UnaryShuffleT indices X2 a5) => UnaryShuffleT indices X2 (a0, a1, a2, a3, a4, a5) where
  unaryShuffle (MkTuple6X2 x0 x1 x2 x3 x4 x5) = MkTuple6X2 (unaryShuffle @indices x0) (unaryShuffle @indices x1) (unaryShuffle @indices x2) (unaryShuffle @indices x3) (unaryShuffle @indices x4) (unaryShuffle @indices x5)
  {-# INLINE unaryShuffle #-}
instance (BinaryShuffleT indices X2 a0, BinaryShuffleT indices X2 a1, BinaryShuffleT indices X2 a2, BinaryShuffleT indices X2 a3, BinaryShuffleT indices X2 a4, BinaryShuffleT indices X2 a5) => BinaryShuffleT indices X2 (a0, a1, a2, a3, a4, a5) where
  binaryShuffle (MkTuple6X2 x0 x1 x2 x3 x4 x5) (MkTuple6X2 y0 y1 y2 y3 y4 y5) = MkTuple6X2 (binaryShuffle @indices x0 y0) (binaryShuffle @indices x1 y1) (binaryShuffle @indices x2 y2) (binaryShuffle @indices x3 y3) (binaryShuffle @indices x4 y4) (binaryShuffle @indices x5 y5)
  {-# INLINE binaryShuffle #-}
instance (Semigroup (X2 a0), Semigroup (X2 a1), Semigroup (X2 a2), Semigroup (X2 a3), Semigroup (X2 a4), Semigroup (X2 a5)) => Semigroup (X2 (a0, a1, a2, a3, a4, a5)) where
  MkTuple6X2 x0 x1 x2 x3 x4 x5 <> MkTuple6X2 y0 y1 y2 y3 y4 y5 = MkTuple6X2 (x0 <> y0) (x1 <> y1) (x2 <> y2) (x3 <> y3) (x4 <> y4) (x5 <> y5)
  {-# INLINE (<>) #-}
instance (Monoid (X2 a0), Monoid (X2 a1), Monoid (X2 a2), Monoid (X2 a3), Monoid (X2 a4), Monoid (X2 a5)) => Monoid (X2 (a0, a1, a2, a3, a4, a5)) where
  mempty = MkTuple6X2 mempty mempty mempty mempty mempty mempty
  {-# INLINE mempty #-}
instance (PackX2 X2 a, PackX2 X2 b) => LiftSIMD X2 a b where
  liftSIMD f !v = case unpackX2 v of (x0, x1) -> mkX2 (f x0) (f x1)
  {-# INLINE liftSIMD #-}
instance (PackX2 X2 a, PackX2 X2 b, PackX2 X2 c) => LiftSIMD2 X2 a b c where
  liftSIMD2 f !u !v = case unpackX2 u of (x0, x1) -> case unpackX2 v of (y0, y1) -> mkX2 (f x0 y0) (f x1 y1)
  {-# INLINE liftSIMD2 #-}
instance LiftConstructor X2 where
  mkTuple2 = MkTuple2X2
  mkTuple3 = MkTuple3X2
  mkTuple4 = MkTuple4X2
  mkTuple5 = MkTuple5X2
  mkTuple6 = MkTuple6X2
  deconstructTuple2 (MkTuple2X2 v0 v1) = (v0, v1)
  deconstructTuple3 (MkTuple3X2 v0 v1 v2) = (v0, v1, v2)
  deconstructTuple4 (MkTuple4X2 v0 v1 v2 v3) = (v0, v1, v2, v3)
  deconstructTuple5 (MkTuple5X2 v0 v1 v2 v3 v4) = (v0, v1, v2, v3, v4)
  deconstructTuple6 (MkTuple6X2 v0 v1 v2 v3 v4 v5) = (v0, v1, v2, v3, v4, v5)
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
  mkComplex = MkComplexX2
  deconstructComplex (MkComplexX2 x y) = (x, y)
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
instance (Broadcast X2 a, SelectableF X2 a) => LiftMaybe X2 a where
  mkMaybe = MkMaybeX2
  mkJust = MkMaybeX2 (broadcast True)
  isJust' (MkMaybeX2 x _) = x
  fromJust' (MkMaybeX2 _ y) = y
  fromMaybe' x (MkMaybeX2 y z) = selectF y z x
  maybe' d f (MkMaybeX2 x y) = select x (f y) d
  fmapMaybe f (MkMaybeX2 x y) = MkMaybeX2 x (f y)
  lift2Maybe f (MkMaybeX2 x y) (MkMaybeX2 u v) = MkMaybeX2 (x B..&. u) (f y v)
  bindMaybe (MkMaybeX2 x y) f = case f y of MkMaybeX2 u v -> MkMaybeX2 (x B..&. u) v
  joinMaybe (MkMaybeX2 x (MkMaybeX2 y z)) = MkMaybeX2 (x B..&. y) z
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
deriving via WrappedMulti X2 a instance SelectableF X2 a => Selectable (X2 a)
deriving via WrappedMulti X2 a instance NumF X2 a => Num (X2 a)
deriving via WrappedMulti X2 a instance FractionalF X2 a => Fractional (X2 a)
deriving via WrappedMulti X2 a instance FloatingF X2 a => Floating (X2 a)
