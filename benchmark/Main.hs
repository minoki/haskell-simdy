import           Data.Simdy (X16, X32, X4, X64, X8)
import qualified Data.Simdy.Fusible as F
import qualified Data.Simdy.Vector.Generic as V.SIMD
import qualified Data.Vector.Unboxed as VU
import           Test.Tasty.Bench

dotProdVU :: VU.Vector Float -> VU.Vector Float -> Float
dotProdVU a b = VU.foldl' (+) 0 (VU.zipWith (*) a b)

dotProdX4 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdX4 a b = V.SIMD.fold' @X4 (+) 0 (V.SIMD.zipWith @X4 (*) a b)

dotProdX8 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdX8 a b = V.SIMD.fold' @X8 (+) 0 (V.SIMD.zipWith @X8 (*) a b)

dotProdX16 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdX16 a b = V.SIMD.fold' @X16 (+) 0 (V.SIMD.zipWith @X16 (*) a b)

dotProdX32 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdX32 a b = V.SIMD.fold' @X32 (+) 0 (V.SIMD.zipWith @X32 (*) a b)

dotProdX64 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdX64 a b = V.SIMD.fold' @X64 (+) 0 (V.SIMD.zipWith @X64 (*) a b)

dotProdFVU :: VU.Vector Float -> VU.Vector Float -> Float
dotProdFVU a b = VU.foldl' (F.+) 0 (VU.zipWith (F.*) a b)

dotProdFX4 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdFX4 a b = V.SIMD.fold' @X4 (F.+) 0 (V.SIMD.zipWith @X4 (F.*) a b)

dotProdFX8 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdFX8 a b = V.SIMD.fold' @X8 (F.+) 0 (V.SIMD.zipWith @X8 (F.*) a b)

dotProdFX16 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdFX16 a b = V.SIMD.fold' @X16 (F.+) 0 (V.SIMD.zipWith @X16 (F.*) a b)

dotProdFX32 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdFX32 a b = V.SIMD.fold' @X32 (F.+) 0 (V.SIMD.zipWith @X32 (F.*) a b)

dotProdFX64 :: VU.Vector Float -> VU.Vector Float -> Float
dotProdFX64 a b = V.SIMD.fold' @X64 (F.+) 0 (V.SIMD.zipWith @X64 (F.*) a b)

dotProdVU_D :: VU.Vector Double -> VU.Vector Double -> Double
dotProdVU_D a b = VU.foldl' (+) 0 (VU.zipWith (*) a b)

dotProdX4_D :: VU.Vector Double -> VU.Vector Double -> Double
dotProdX4_D a b = V.SIMD.fold' @X4 (+) 0 (V.SIMD.zipWith @X4 (*) a b)

dotProdX8_D :: VU.Vector Double -> VU.Vector Double -> Double
dotProdX8_D a b = V.SIMD.fold' @X8 (+) 0 (V.SIMD.zipWith @X8 (*) a b)

dotProdX16_D :: VU.Vector Double -> VU.Vector Double -> Double
dotProdX16_D a b = V.SIMD.fold' @X16 (+) 0 (V.SIMD.zipWith @X16 (*) a b)

dotProdX32_D :: VU.Vector Double -> VU.Vector Double -> Double
dotProdX32_D a b = V.SIMD.fold' @X32 (+) 0 (V.SIMD.zipWith @X32 (*) a b)

dotProdX64_D :: VU.Vector Double -> VU.Vector Double -> Double
dotProdX64_D a b = V.SIMD.fold' @X64 (+) 0 (V.SIMD.zipWith @X64 (*) a b)

main :: IO ()
main = defaultMain
  [ bgroup "dotProd (Float)"
    [ bench "baseline" $ nf (uncurry dotProdVU) (vecA, vecB)
    , bench "X4" $ nf (uncurry dotProdX4) (vecA, vecB)
    , bench "X8" $ nf (uncurry dotProdX8) (vecA, vecB)
    , bench "X16" $ nf (uncurry dotProdX16) (vecA, vecB)
    , bench "X32" $ nf (uncurry dotProdX32) (vecA, vecB)
    , bench "X64" $ nf (uncurry dotProdX64) (vecA, vecB)
    ]
  , bgroup "dotProd (Float, may use FMA)"
    [ bench "baseline" $ nf (uncurry dotProdFVU) (vecA, vecB)
    , bench "X4" $ nf (uncurry dotProdFX4) (vecA, vecB)
    , bench "X8" $ nf (uncurry dotProdFX8) (vecA, vecB)
    , bench "X16" $ nf (uncurry dotProdFX16) (vecA, vecB)
    , bench "X32" $ nf (uncurry dotProdFX32) (vecA, vecB)
    , bench "X64" $ nf (uncurry dotProdFX64) (vecA, vecB)
    ]
  , bgroup "dotProd (Double)"
    [ bench "baseline" $ nf (uncurry dotProdVU_D) (vecA_D, vecB_D)
    , bench "X4" $ nf (uncurry dotProdX4_D) (vecA_D, vecB_D)
    , bench "X8" $ nf (uncurry dotProdX8_D) (vecA_D, vecB_D)
    , bench "X16" $ nf (uncurry dotProdX16_D) (vecA_D, vecB_D)
    , bench "X32" $ nf (uncurry dotProdX32_D) (vecA_D, vecB_D)
    , bench "X64" $ nf (uncurry dotProdX64_D) (vecA_D, vecB_D)
    ]
  ]
  where
    vecA, vecB :: VU.Vector Float
    vecA = VU.fromList [0..10000]
    vecB = VU.fromList [10000,9999..0]
    vecA_D, vecB_D :: VU.Vector Double
    vecA_D = VU.fromList [0..10000]
    vecB_D = VU.fromList [10000,9999..0]
