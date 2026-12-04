-- |
-- Vectors of 'Maybe' values.
--
-- A vector of type @x (Maybe a)@ is stored as a mask of 'Just' lanes
-- together with a vector of payloads (lanes that are 'Nothing' hold a
-- 'Data.Default.def' value). The primed functions are lane-wise counterparts
-- of the functions in "Data.Maybe".
module Data.Simdy.Maybe where
import           Data.Default (Default)
import qualified Data.Simdy.Internal.Class as Internal
import           Data.Simdy.Internal.Default (SIMD, SIMDElement)

-- | @mkMaybe m v@ is a vector whose lanes are @Just@ the corresponding lane of @v@
-- where @m@ is 'True', and 'Nothing' elsewhere.
mkMaybe :: (SIMD x, SIMDElement a) => x Bool -> x a -> x (Maybe a)
mkMaybe = Internal.mkMaybe
{-# INLINE mkMaybe #-}

-- | Wrap every lane in 'Just'.
mkJust :: (SIMD x, SIMDElement a) => x a -> x (Maybe a)
mkJust = Internal.mkJust
{-# INLINE mkJust #-}

-- | A vector whose lanes are all 'Nothing'.
mkNothing :: (SIMD x, Default a, SIMDElement a) => x (Maybe a)
mkNothing = Internal.mkNothing
{-# INLINE mkNothing #-}

-- | Lane-wise 'Data.Maybe.isJust'.
isJust' :: (SIMD x, SIMDElement a) => x (Maybe a) -> x Bool
isJust' = Internal.isJust'
{-# INLINE isJust' #-}

-- | Lane-wise 'Data.Maybe.isNothing'.
isNothing' :: (SIMD x, SIMDElement a) => x (Maybe a) -> x Bool
isNothing' = Internal.isNothing'
{-# INLINE isNothing' #-}

-- | Extract the payloads. Unlike 'Data.Maybe.fromJust', this never fails:
-- 'Nothing' lanes yield 'Data.Default.def'.
fromJust' :: (SIMD x, Default a, SIMDElement a) => x (Maybe a) -> x a
fromJust' = Internal.fromJust'
{-# INLINE fromJust' #-}

-- | Lane-wise 'Data.Maybe.fromMaybe': 'Nothing' lanes are taken from the first argument.
fromMaybe' :: (SIMD x, SIMDElement a) => x a -> x (Maybe a) -> x a
fromMaybe' = Internal.fromMaybe'
{-# INLINE fromMaybe' #-}

-- | Lane-wise 'maybe': apply the function to the payloads and use the first
-- argument for 'Nothing' lanes.
maybe' :: (SIMD x, SIMDElement a, SIMDElement b) => x b -> (x a -> x b) -> x (Maybe a) -> x b
maybe' = Internal.maybe'
{-# INLINE maybe' #-}

-- | Lane-wise 'fmap' for 'Maybe'. The function is applied to the whole payload
-- vector, and the result is masked by the 'Just' lanes of the input.
fmapMaybe :: (SIMD x, SIMDElement a, SIMDElement b) => (x a -> x b) -> x (Maybe a) -> x (Maybe b)
fmapMaybe = Internal.fmapMaybe
{-# INLINE fmapMaybe #-}

-- | Lane-wise 'Control.Applicative.liftA2' for 'Maybe'. A lane of the result is
-- 'Just' only if both corresponding input lanes are 'Just'.
lift2Maybe :: (SIMD x, {- Default a, Default b, -} SIMDElement a, SIMDElement b, SIMDElement c) => (x a -> x b -> x c) -> x (Maybe a) -> x (Maybe b) -> x (Maybe c)
lift2Maybe = Internal.lift2Maybe
-- lift2Maybe f x y = Internal.mkMaybe (Internal.isJust' x .&. Internal.isJust' y) (f (Internal.fromJust' x) (Internal.fromJust' y))
{-# INLINE lift2Maybe #-}

-- | Lane-wise @('>>=')@ for 'Maybe'. A lane of the result is 'Just' only if
-- the input lane is 'Just' and the function yields 'Just' for it.
bindMaybe :: (SIMD x, {- Default a, Default b, -} SIMDElement a, SIMDElement b) => x (Maybe a) -> (x a -> x (Maybe b)) -> x (Maybe b)
bindMaybe = Internal.bindMaybe
-- bindMaybe x f = let y = f (Internal.fromJust' x)
--                 in Internal.mkMaybe (Internal.isJust' x .&. Internal.isJust' y) (Internal.fromJust' y)
{-# INLINE bindMaybe #-}

-- | Lane-wise 'Control.Monad.join' for 'Maybe'.
joinMaybe :: (SIMD x, SIMDElement a) => x (Maybe (Maybe a)) -> x (Maybe a)
joinMaybe = Internal.joinMaybe
{-# INLINE joinMaybe #-}
