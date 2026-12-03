{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MonoLocalBinds #-}
import           Data.Proxy
import           Data.Simdy (X16, X32, X4, X8)
import           Data.Simdy.FMA
import qualified Data.Vector.Unboxed as VU
import           MatMul
import           Test.Tasty.Bench

main :: IO ()
main = defaultMain
  [ bgroup "matMul 1000 Float" $
    [ bench "matMulNaive" $ nf (uncurry matMulNaive) (mat1000A, mat1000B)
    , bench "matMulTranspose" $ nf (uncurry matMulTranspose) (mat1000A, mat1000B)
    , bench "matMulBlock 8 8 8" $ nf (uncurry $ matMulBlock 8 8 8) (mat1000A, mat1000B)
    , bench "matMulBlock 16 16 16" $ nf (uncurry $ matMulBlock 16 16 16) (mat1000A, mat1000B)
    , bench "matMulBlock 32 32 32" $ nf (uncurry $ matMulBlock 32 32 32) (mat1000A, mat1000B)
    , bench "matMulSIMD X4" $ nf (uncurry (matMulSIMD (Proxy @X4))) (mat1000A, mat1000B)
    , bench "matMulSIMD X8" $ nf (uncurry (matMulSIMD (Proxy @X8))) (mat1000A, mat1000B)
    , bench "matMulSIMD X16" $ nf (uncurry (matMulSIMD (Proxy @X16))) (mat1000A, mat1000B)
    , bench "matMulSIMD X32" $ nf (uncurry (matMulSIMD (Proxy @X32))) (mat1000A, mat1000B)
    -- , bench "matMulSIMD X64" $ nf (uncurry (matMulSIMD (Proxy @X64))) (mat1000A, mat1000B)
    , bench "matMulSIMD_4_3 X4" $ nf (uncurry (matMulSIMD_4_3 (Proxy @X4))) (mat1000A, mat1000B)
    , bench "matMulSIMD_4_3 X8" $ nf (uncurry (matMulSIMD_4_3 (Proxy @X8))) (mat1000A, mat1000B)
    , bench "matMulSIMD_4_3 X16" $ nf (uncurry (matMulSIMD_4_3 (Proxy @X16))) (mat1000A, mat1000B)
    , bench "matMulBlockSIMD X8 8 8 8" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 8 8 8) (mat1000A, mat1000B)
    , bench "matMulBlockSIMD X8 16 16 16" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 16 16 16) (mat1000A, mat1000B)
    , bench "matMulBlockSIMD X8 32 32 32" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 32 32 32) (mat1000A, mat1000B)
    , bench "matMulBlockSIMD X8 32 64 32" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 32 64 32) (mat1000A, mat1000B)
    , bench "matMulBlockSIMD X8 32 128 32" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 32 128 32) (mat1000A, mat1000B)
    , bench "matMulBlockSIMDX8 32 128 32" $ nf (uncurry $ matMulBlockSIMDX8 32 128 32) (mat1000A, mat1000B)
    ] ++ case isFMAAvailable of
      Just MkFMAWitness ->
        [ bench "matMulFMA X4" $ nf (uncurry (matMulFMA (Proxy @X4))) (mat1000A, mat1000B)
        , bench "matMulFMA X8" $ nf (uncurry (matMulFMA (Proxy @X8))) (mat1000A, mat1000B)
        , bench "matMulFMA X16" $ nf (uncurry (matMulFMA (Proxy @X16))) (mat1000A, mat1000B)
        , bench "matMulFMA X32" $ nf (uncurry (matMulFMA (Proxy @X32))) (mat1000A, mat1000B)
        -- , bench "matMulFMA X64" $ nf (uncurry (matMulFMA (Proxy @X64))) (mat1000A, mat1000B)
        ]
      Nothing -> []
  , bgroup "matMul 2000 Float" $
    [ bench "matMulNaive" $ nf (uncurry matMulNaive) (mat2000A, mat2000B)
    , bench "matMulTranspose" $ nf (uncurry matMulTranspose) (mat2000A, mat2000B)
    , bench "matMulBlock 8 8 8" $ nf (uncurry $ matMulBlock 8 8 8) (mat2000A, mat2000B)
    , bench "matMulBlock 16 16 16" $ nf (uncurry $ matMulBlock 16 16 16) (mat2000A, mat2000B)
    , bench "matMulBlock 32 32 32" $ nf (uncurry $ matMulBlock 32 32 32) (mat2000A, mat2000B)
    , bench "matMulSIMD X4" $ nf (uncurry (matMulSIMD (Proxy @X4))) (mat2000A, mat2000B)
    , bench "matMulSIMD X8" $ nf (uncurry (matMulSIMD (Proxy @X8))) (mat2000A, mat2000B)
    , bench "matMulSIMD X16" $ nf (uncurry (matMulSIMD (Proxy @X16))) (mat2000A, mat2000B)
    , bench "matMulSIMD X32" $ nf (uncurry (matMulSIMD (Proxy @X32))) (mat2000A, mat2000B)
    -- , bench "matMulSIMD X64" $ nf (uncurry (matMulSIMD (Proxy @X64))) (mat2000A, mat2000B)
    , bench "matMulSIMD_4_3 X4" $ nf (uncurry (matMulSIMD_4_3 (Proxy @X4))) (mat2000A, mat2000B)
    , bench "matMulSIMD_4_3 X8" $ nf (uncurry (matMulSIMD_4_3 (Proxy @X8))) (mat2000A, mat2000B)
    , bench "matMulSIMD_4_3 X16" $ nf (uncurry (matMulSIMD_4_3 (Proxy @X16))) (mat2000A, mat2000B)
    , bench "matMulBlockSIMD X8 8 8 8" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 8 8 8) (mat2000A, mat2000B)
    , bench "matMulBlockSIMD X8 16 16 16" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 16 16 16) (mat2000A, mat2000B)
    , bench "matMulBlockSIMD X8 32 32 32" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 32 32 32) (mat2000A, mat2000B)
    , bench "matMulBlockSIMD X8 32 64 32" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 32 64 32) (mat2000A, mat2000B)
    , bench "matMulBlockSIMD X8 32 128 32" $ nf (uncurry $ matMulBlockSIMD (Proxy @X8) 32 128 32) (mat2000A, mat2000B)
    , bench "matMulBlockSIMDX8 32 128 32" $ nf (uncurry $ matMulBlockSIMDX8 32 128 32) (mat2000A, mat2000B)
    ] ++ case isFMAAvailable of
      Just MkFMAWitness ->
        [ bench "matMulFMA X4" $ nf (uncurry (matMulFMA (Proxy @X4))) (mat2000A, mat2000B)
        , bench "matMulFMA X8" $ nf (uncurry (matMulFMA (Proxy @X8))) (mat2000A, mat2000B)
        , bench "matMulFMA X16" $ nf (uncurry (matMulFMA (Proxy @X16))) (mat2000A, mat2000B)
        , bench "matMulFMA X32" $ nf (uncurry (matMulFMA (Proxy @X32))) (mat2000A, mat2000B)
        -- , bench "matMulFMA X64" $ nf (uncurry (matMulFMA (Proxy @X64))) (mat2000A, mat2000B)
        ]
      Nothing -> []
  ]
  where
    mat1000A :: Mat 1000 1000 Float
    mat1000A = MkMat (VU.enumFromN 0 (1000 * 1000))
    mat1000B :: Mat 1000 1000 Float
    mat1000B = MkMat (VU.enumFromN 0 (1000 * 1000))
    mat2000A :: Mat 2000 2000 Float
    mat2000A = MkMat (VU.enumFromN 0 (2000 * 2000))
    mat2000B :: Mat 2000 2000 Float
    mat2000B = MkMat (VU.enumFromN 0 (2000 * 2000))
