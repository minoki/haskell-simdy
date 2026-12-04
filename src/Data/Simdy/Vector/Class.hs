{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}
-- |
-- Type classes connecting SIMD operations with the @vector@ library.
--
-- 'SIMDMVector' and 'SIMDVector' extend 'Data.Vector.Generic.Mutable.MVector'
-- and 'Data.Vector.Generic.Vector' with multi-element (SIMD-width) read\/write operations.
-- 'MultiUnbox' bundles these for 'Data.Vector.Unboxed.Unbox' vectors.
module Data.Simdy.Vector.Class where
import           Control.Applicative (liftA3)
import           Control.Monad (liftM4, liftM5)
import           Control.Monad.Primitive (unsafePrimToST)
import           Data.Array.Byte (ByteArray (..), MutableByteArray (..))
import           Data.Complex (Complex)
import           Data.Int (Int16, Int32, Int64, Int8)
import           Data.Monoid (Product, Sum)
import           Data.Semigroup (All, Any, Max, Min)
import           Data.Simdy.Internal.Class
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Generic.Mutable as VGM
import qualified Data.Vector.Primitive as VP
import qualified Data.Vector.Primitive.Mutable as VPM
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Base as VUB
import qualified Data.Vector.Unboxed.Mutable as VUM
import           Data.Word (Word16, Word32, Word64, Word8)
import           Foreign.ForeignPtr (withForeignPtr)
import           GHC.Int (Int (I#))
import           GHC.ST (ST (..))
import           System.IO.Unsafe (unsafeDupablePerformIO)

-- | Mutable vectors that support SIMD-width read and write.
class (VGM.MVector v a, KnownSIMDLength x) => SIMDMVector v x a where
  -- | Read a SIMD vector starting at the given index. The index is in elements, not vectors.
  unsafeReadMulti :: v s a -> Int -> ST s (x a)
  -- | Write a SIMD vector starting at the given index.
  unsafeWriteMulti :: v s a -> Int -> x a -> ST s ()

-- | Immutable vectors that support SIMD-width indexing.
class (VG.Vector v a, SIMDMVector (VG.Mutable v) x a) => SIMDVector v x a where
  -- | Index a SIMD vector starting at the given element offset.
  unsafeIndexMulti :: v a -> Int -> x a

-- | Convenience class bundling 'SIMDVector' and 'SIMDMVector' for 'Data.Vector.Unboxed.Unbox' types.
class (SIMDVector VU.Vector x a, SIMDMVector VUM.MVector x a, VU.Unbox a) => MultiUnbox x a

--
-- Primitive Vectors
--

instance MultiPrim x a => SIMDMVector VPM.MVector x a where
  unsafeReadMulti (VPM.MVector offset _length (MutableByteArray mba#)) i = case offset + i of
    I# i# -> ST (readByteArraySIMD# mba# i#)
  unsafeWriteMulti (VPM.MVector offset _length (MutableByteArray mba#)) i !v = case offset + i of
    I# i# -> ST (\s -> (# writeByteArraySIMD# mba# i# v s, () #))
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x a => SIMDVector VP.Vector x a where
  unsafeIndexMulti (VP.Vector offset _length (ByteArray ba#)) i = case offset + i of
    I# i# -> indexByteArraySIMD# ba# i#
  {-# INLINE unsafeIndexMulti #-}

--
-- Unboxed Vectors
--

instance MultiPrim x Float => SIMDMVector VUM.MVector x Float where
  unsafeReadMulti (VUB.MV_Float v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Float v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Float => SIMDVector VU.Vector x Float where
  unsafeIndexMulti (VUB.V_Float v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Double => SIMDMVector VUM.MVector x Double where
  unsafeReadMulti (VUB.MV_Double v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Double v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Double => SIMDVector VU.Vector x Double where
  unsafeIndexMulti (VUB.V_Double v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Int8 => SIMDMVector VUM.MVector x Int8 where
  unsafeReadMulti (VUB.MV_Int8 v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Int8 v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Int8 => SIMDVector VU.Vector x Int8 where
  unsafeIndexMulti (VUB.V_Int8 v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Int16 => SIMDMVector VUM.MVector x Int16 where
  unsafeReadMulti (VUB.MV_Int16 v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Int16 v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Int16 => SIMDVector VU.Vector x Int16 where
  unsafeIndexMulti (VUB.V_Int16 v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Int32 => SIMDMVector VUM.MVector x Int32 where
  unsafeReadMulti (VUB.MV_Int32 v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Int32 v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Int32 => SIMDVector VU.Vector x Int32 where
  unsafeIndexMulti (VUB.V_Int32 v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Int64 => SIMDMVector VUM.MVector x Int64 where
  unsafeReadMulti (VUB.MV_Int64 v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Int64 v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Int64 => SIMDVector VU.Vector x Int64 where
  unsafeIndexMulti (VUB.V_Int64 v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Word8 => SIMDMVector VUM.MVector x Word8 where
  unsafeReadMulti (VUB.MV_Word8 v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Word8 v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Word8 => SIMDVector VU.Vector x Word8 where
  unsafeIndexMulti (VUB.V_Word8 v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Word16 => SIMDMVector VUM.MVector x Word16 where
  unsafeReadMulti (VUB.MV_Word16 v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Word16 v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Word16 => SIMDVector VU.Vector x Word16 where
  unsafeIndexMulti (VUB.V_Word16 v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Word32 => SIMDMVector VUM.MVector x Word32 where
  unsafeReadMulti (VUB.MV_Word32 v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Word32 v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Word32 => SIMDVector VU.Vector x Word32 where
  unsafeIndexMulti (VUB.V_Word32 v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Word64 => SIMDMVector VUM.MVector x Word64 where
  unsafeReadMulti (VUB.MV_Word64 v) = unsafeReadMulti v
  unsafeWriteMulti (VUB.MV_Word64 v) = unsafeWriteMulti v
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance MultiPrim x Word64 => SIMDVector VU.Vector x Word64 where
  unsafeIndexMulti (VUB.V_Word64 v) = unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance (MultiPrim x Word8, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => SIMDMVector VUM.MVector x Bool where
  unsafeReadMulti (VUB.MV_Bool v) i = (Data.Simdy.Internal.Class./= broadcast 0) <$> unsafeReadMulti @_ @x v i
  unsafeWriteMulti (VUB.MV_Bool v) i b = unsafeWriteMulti @_ @x v i (select b 1 0)
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (MultiPrim x Word8, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => SIMDVector VU.Vector x Bool where
  unsafeIndexMulti (VUB.V_Bool v) = (Data.Simdy.Internal.Class./= broadcast 0) . unsafeIndexMulti @_ @x v
  {-# INLINE unsafeIndexMulti #-}

instance (LiftConstructor x, SIMDMVector VUM.MVector x a, VU.Unbox a) => SIMDMVector VUM.MVector x (Sum a) where
  unsafeReadMulti (VUB.MV_Sum v) !i = mkSum <$> unsafeReadMulti v i
  unsafeWriteMulti (VUB.MV_Sum v) !i = unsafeWriteMulti v i . getSum'
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (LiftConstructor x, SIMDVector VU.Vector x a, VU.Unbox a) => SIMDVector VU.Vector x (Sum a) where
  unsafeIndexMulti (VUB.V_Sum v) = mkSum . unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance (LiftConstructor x, SIMDMVector VUM.MVector x a, VU.Unbox a) => SIMDMVector VUM.MVector x (Product a) where
  unsafeReadMulti (VUB.MV_Product v) !i = mkProduct <$> unsafeReadMulti v i
  unsafeWriteMulti (VUB.MV_Product v) !i = unsafeWriteMulti v i . getProduct'
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (LiftConstructor x, SIMDVector VU.Vector x a, VU.Unbox a) => SIMDVector VU.Vector x (Product a) where
  unsafeIndexMulti (VUB.V_Product v) = mkProduct . unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance (LiftConstructor x, SIMDMVector VUM.MVector x a, VU.Unbox a) => SIMDMVector VUM.MVector x (Min a) where
  unsafeReadMulti (VUB.MV_Min v) !i = mkMin <$> unsafeReadMulti v i
  unsafeWriteMulti (VUB.MV_Min v) !i = unsafeWriteMulti v i . getMin'
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (LiftConstructor x, SIMDVector VU.Vector x a, VU.Unbox a) => SIMDVector VU.Vector x (Min a) where
  unsafeIndexMulti (VUB.V_Min v) = mkMin . unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance (LiftConstructor x, SIMDMVector VUM.MVector x a, VU.Unbox a) => SIMDMVector VUM.MVector x (Max a) where
  unsafeReadMulti (VUB.MV_Max v) !i = mkMax <$> unsafeReadMulti v i
  unsafeWriteMulti (VUB.MV_Max v) !i = unsafeWriteMulti v i . getMax'
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (LiftConstructor x, SIMDVector VU.Vector x a, VU.Unbox a) => SIMDVector VU.Vector x (Max a) where
  unsafeIndexMulti (VUB.V_Max v) = mkMax . unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance (MultiPrim x Word8, LiftConstructor x, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => SIMDMVector VUM.MVector x All where
  unsafeReadMulti (VUB.MV_All v) !i = mkAll <$> unsafeReadMulti v i
  unsafeWriteMulti (VUB.MV_All v) !i = unsafeWriteMulti v i . getAll'
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (MultiPrim x Word8, LiftConstructor x, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => SIMDVector VU.Vector x All where
  unsafeIndexMulti (VUB.V_All v) = mkAll . unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance (MultiPrim x Word8, LiftConstructor x, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => SIMDMVector VUM.MVector x Any where
  unsafeReadMulti (VUB.MV_Any v) !i = mkAny <$> unsafeReadMulti v i
  unsafeWriteMulti (VUB.MV_Any v) !i = unsafeWriteMulti v i . getAny'
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (MultiPrim x Word8, LiftConstructor x, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => SIMDVector VU.Vector x Any where
  unsafeIndexMulti (VUB.V_Any v) = mkAny . unsafeIndexMulti v
  {-# INLINE unsafeIndexMulti #-}

instance (KnownSIMDLength x, Broadcast x ()) => SIMDMVector VUM.MVector x () where
  unsafeReadMulti (VUB.MV_Unit _) _ = pure (broadcast ())
  unsafeWriteMulti (VUB.MV_Unit _) _ _ = pure ()
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (KnownSIMDLength x, Broadcast x ()) => SIMDVector VU.Vector x () where
  unsafeIndexMulti (VUB.V_Unit _) _ = broadcast ()
  {-# INLINE unsafeIndexMulti #-}

instance (SIMDMVector VUM.MVector x a, SIMDMVector VUM.MVector x b, LiftConstructor x, VU.Unbox a, VU.Unbox b) => SIMDMVector VUM.MVector x (a, b) where
  unsafeReadMulti (VUB.MV_2 _ va vb) !i = liftA2 mkTuple2 (unsafeReadMulti va i) (unsafeReadMulti vb i)
  unsafeWriteMulti (VUB.MV_2 _ va vb) !i t = case deconstructTuple2 t of
    (a, b) -> unsafeWriteMulti va i a >> unsafeWriteMulti vb i b
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (SIMDVector VU.Vector x a, SIMDVector VU.Vector x b, LiftConstructor x, VU.Unbox a, VU.Unbox b) => SIMDVector VU.Vector x (a, b) where
  unsafeIndexMulti (VUB.V_2 _ va vb) !i = mkTuple2 (unsafeIndexMulti va i) (unsafeIndexMulti vb i)
  {-# INLINE unsafeIndexMulti #-}

instance (SIMDMVector VUM.MVector x a, SIMDMVector VUM.MVector x b, SIMDMVector VUM.MVector x c, LiftConstructor x, VU.Unbox a, VU.Unbox b, VU.Unbox c) => SIMDMVector VUM.MVector x (a, b, c) where
  unsafeReadMulti (VUB.MV_3 _ va vb vc) !i = liftA3 mkTuple3 (unsafeReadMulti va i) (unsafeReadMulti vb i) (unsafeReadMulti vc i)
  unsafeWriteMulti (VUB.MV_3 _ va vb vc) !i t = case deconstructTuple3 t of
    (a, b, c) -> unsafeWriteMulti va i a >> unsafeWriteMulti vb i b >> unsafeWriteMulti vc i c
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (SIMDVector VU.Vector x a, SIMDVector VU.Vector x b, SIMDVector VU.Vector x c, LiftConstructor x, VU.Unbox a, VU.Unbox b, VU.Unbox c) => SIMDVector VU.Vector x (a, b, c) where
  unsafeIndexMulti (VUB.V_3 _ va vb vc) !i = mkTuple3 (unsafeIndexMulti va i) (unsafeIndexMulti vb i) (unsafeIndexMulti vc i)
  {-# INLINE unsafeIndexMulti #-}

instance (SIMDMVector VUM.MVector x a, SIMDMVector VUM.MVector x b, SIMDMVector VUM.MVector x c, SIMDMVector VUM.MVector x d, LiftConstructor x, VU.Unbox a, VU.Unbox b, VU.Unbox c, VU.Unbox d) => SIMDMVector VUM.MVector x (a, b, c, d) where
  unsafeReadMulti (VUB.MV_4 _ va vb vc vd) !i = liftM4 mkTuple4 (unsafeReadMulti va i) (unsafeReadMulti vb i) (unsafeReadMulti vc i) (unsafeReadMulti vd i)
  unsafeWriteMulti (VUB.MV_4 _ va vb vc vd) !i t = case deconstructTuple4 t of
    (a, b, c, d) -> unsafeWriteMulti va i a >> unsafeWriteMulti vb i b >> unsafeWriteMulti vc i c >> unsafeWriteMulti vd i d
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (SIMDVector VU.Vector x a, SIMDVector VU.Vector x b, SIMDVector VU.Vector x c, SIMDVector VU.Vector x d, LiftConstructor x, VU.Unbox a, VU.Unbox b, VU.Unbox c, VU.Unbox d) => SIMDVector VU.Vector x (a, b, c, d) where
  unsafeIndexMulti (VUB.V_4 _ va vb vc vd) !i = mkTuple4 (unsafeIndexMulti va i) (unsafeIndexMulti vb i) (unsafeIndexMulti vc i) (unsafeIndexMulti vd i)
  {-# INLINE unsafeIndexMulti #-}

instance (SIMDMVector VUM.MVector x a, SIMDMVector VUM.MVector x b, SIMDMVector VUM.MVector x c, SIMDMVector VUM.MVector x d, SIMDMVector VUM.MVector x e, LiftConstructor x, VU.Unbox a, VU.Unbox b, VU.Unbox c, VU.Unbox d, VU.Unbox e) => SIMDMVector VUM.MVector x (a, b, c, d, e) where
  unsafeReadMulti (VUB.MV_5 _ va vb vc vd ve) !i = liftM5 mkTuple5 (unsafeReadMulti va i) (unsafeReadMulti vb i) (unsafeReadMulti vc i) (unsafeReadMulti vd i) (unsafeReadMulti ve i)
  unsafeWriteMulti (VUB.MV_5 _ va vb vc vd ve) !i t = case deconstructTuple5 t of
    (a, b, c, d, e) -> unsafeWriteMulti va i a >> unsafeWriteMulti vb i b >> unsafeWriteMulti vc i c >> unsafeWriteMulti vd i d >> unsafeWriteMulti ve i e
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (SIMDVector VU.Vector x a, SIMDVector VU.Vector x b, SIMDVector VU.Vector x c, SIMDVector VU.Vector x d, SIMDVector VU.Vector x e, LiftConstructor x, VU.Unbox a, VU.Unbox b, VU.Unbox c, VU.Unbox d, VU.Unbox e) => SIMDVector VU.Vector x (a, b, c, d, e) where
  unsafeIndexMulti (VUB.V_5 _ va vb vc vd ve) !i = mkTuple5 (unsafeIndexMulti va i) (unsafeIndexMulti vb i) (unsafeIndexMulti vc i) (unsafeIndexMulti vd i) (unsafeIndexMulti ve i)
  {-# INLINE unsafeIndexMulti #-}

instance (SIMDMVector VUM.MVector x a, SIMDMVector VUM.MVector x b, SIMDMVector VUM.MVector x c, SIMDMVector VUM.MVector x d, SIMDMVector VUM.MVector x e, SIMDMVector VUM.MVector x f, LiftConstructor x, VU.Unbox a, VU.Unbox b, VU.Unbox c, VU.Unbox d, VU.Unbox e, VU.Unbox f) => SIMDMVector VUM.MVector x (a, b, c, d, e, f) where
  unsafeReadMulti (VUB.MV_6 _ va vb vc vd ve vf) !i = do
    !a <- unsafeReadMulti va i
    !b <- unsafeReadMulti vb i
    !c <- unsafeReadMulti vc i
    !d <- unsafeReadMulti vd i
    !e <- unsafeReadMulti ve i
    !f <- unsafeReadMulti vf i
    pure (mkTuple6 a b c d e f)
  unsafeWriteMulti (VUB.MV_6 _ va vb vc vd ve vf) !i t = case deconstructTuple6 t of
    (a, b, c, d, e, f) -> do
      unsafeWriteMulti va i a
      unsafeWriteMulti vb i b
      unsafeWriteMulti vc i c
      unsafeWriteMulti vd i d
      unsafeWriteMulti ve i e
      unsafeWriteMulti vf i f
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (SIMDVector VU.Vector x a, SIMDVector VU.Vector x b, SIMDVector VU.Vector x c, SIMDVector VU.Vector x d, SIMDVector VU.Vector x e, SIMDVector VU.Vector x f, LiftConstructor x, VU.Unbox a, VU.Unbox b, VU.Unbox c, VU.Unbox d, VU.Unbox e, VU.Unbox f) => SIMDVector VU.Vector x (a, b, c, d, e, f) where
  unsafeIndexMulti (VUB.V_6 _ va vb vc vd ve vf) !i = mkTuple6 (unsafeIndexMulti va i) (unsafeIndexMulti vb i) (unsafeIndexMulti vc i) (unsafeIndexMulti vd i) (unsafeIndexMulti ve i) (unsafeIndexMulti vf i)
  {-# INLINE unsafeIndexMulti #-}

instance (SIMDMVector VUM.MVector x a, LiftConstructor x, VU.Unbox a) => SIMDMVector VUM.MVector x (Complex a) where
  unsafeReadMulti (VUB.MV_Complex vt) !i = do
    t <- unsafeReadMulti vt i
    let (!x,!y) = deconstructTuple2 t
    pure (MkComplex x y)
  unsafeWriteMulti (VUB.MV_Complex vt) !i z = unsafeWriteMulti vt i (uncurry mkTuple2 (deconstructComplex z))
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (SIMDVector VU.Vector x a, LiftConstructor x, VU.Unbox a) => SIMDVector VU.Vector x (Complex a) where
  unsafeIndexMulti (VUB.V_Complex vt) !i = uncurry mkComplex $ deconstructTuple2 $ unsafeIndexMulti vt i
  {-# INLINE unsafeIndexMulti #-}

instance MultiPrim x Float => MultiUnbox x Float
instance MultiPrim x Double => MultiUnbox x Double
instance MultiPrim x Int8 => MultiUnbox x Int8
instance MultiPrim x Int16 => MultiUnbox x Int16
instance MultiPrim x Int32 => MultiUnbox x Int32
instance MultiPrim x Int64 => MultiUnbox x Int64
instance MultiPrim x Word8 => MultiUnbox x Word8
instance MultiPrim x Word16 => MultiUnbox x Word16
instance MultiPrim x Word32 => MultiUnbox x Word32
instance MultiPrim x Word64 => MultiUnbox x Word64
instance (MultiPrim x Word8, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => MultiUnbox x Bool
instance (LiftConstructor x, MultiUnbox x a) => MultiUnbox x (Sum a)
instance (LiftConstructor x, MultiUnbox x a) => MultiUnbox x (Product a)
instance (LiftConstructor x, MultiUnbox x a) => MultiUnbox x (Min a)
instance (LiftConstructor x, MultiUnbox x a) => MultiUnbox x (Max a)
instance (MultiPrim x Word8, LiftConstructor x, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => MultiUnbox x All
instance (MultiPrim x Word8, LiftConstructor x, Broadcast x Word8, Num (x Word8), Equatable (x Word8), Selectable (x Word8), MaskIsLiftedBool x Word8) => MultiUnbox x Any
instance (LiftConstructor x, MultiUnbox x a) => MultiUnbox x (Complex a)
instance (KnownSIMDLength x, Broadcast x ()) => MultiUnbox x ()
instance (LiftConstructor x, MultiUnbox x a, MultiUnbox x b) => MultiUnbox x (a, b)
instance (LiftConstructor x, MultiUnbox x a, MultiUnbox x b, MultiUnbox x c) => MultiUnbox x (a, b, c)
instance (LiftConstructor x, MultiUnbox x a, MultiUnbox x b, MultiUnbox x c, MultiUnbox x d) => MultiUnbox x (a, b, c, d)
instance (LiftConstructor x, MultiUnbox x a, MultiUnbox x b, MultiUnbox x c, MultiUnbox x d, MultiUnbox x e) => MultiUnbox x (a, b, c, d, e)
instance (LiftConstructor x, MultiUnbox x a, MultiUnbox x b, MultiUnbox x c, MultiUnbox x d, MultiUnbox x e, MultiUnbox x f) => MultiUnbox x (a, b, c, d, e, f)

--
-- Storable Vectors
--

instance (VSM.Storable a, MultiStorable x a) => SIMDMVector VSM.MVector x a where
  unsafeReadMulti (VSM.MVector _ fp) !i = unsafePrimToST (withForeignPtr fp (\ptr -> peekElemOffSIMD ptr i))
  unsafeWriteMulti (VSM.MVector _ fp) !i !v = unsafePrimToST (withForeignPtr fp (\ptr -> pokeElemOffSIMD ptr i v))
  {-# INLINE unsafeReadMulti #-}
  {-# INLINE unsafeWriteMulti #-}

instance (VSM.Storable a, MultiStorable x a) => SIMDVector VS.Vector x a where
  -- Data.Vector.Storable uses Control.Monad.Primitive.unsafeInlineIO. Should we copy it?
  unsafeIndexMulti !v i = unsafeDupablePerformIO (VS.unsafeWith v (\ptr -> peekElemOffSIMD ptr i))
  {-# INLINE unsafeIndexMulti #-}
