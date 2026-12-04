-- Run as 'cabal run script/GenVL.hs'
{- cabal:
build-depends: base
default-language: GHC2021
-}
import qualified Data.List as List

infixr 5 <+>
(<+>) :: String -> String -> String
s <+> t = s ++ ' ' : t

commaSep :: [String] -> String
commaSep = List.intercalate ", "

spaceSep :: [String] -> String
spaceSep = List.intercalate " "

properVecTypes :: [String]
properVecTypes = ["X2","X4","X8","X16","X32","X64"]

intishTypes :: [String]
intishTypes = ["Int8", "Int16", "Int32", "Int64", "Word8", "Word16", "Word32", "Word64"]

genMod :: String -> [String] -> String -> String
genMod name imports comment = unlines $
  ["-- This file was created by script/GenVL.hs. Do not edit by hand!"
  ,comment
  ,"{-# LANGUAGE DataKinds #-}"
  ,"{-# LANGUAGE MonoLocalBinds #-}"
  ,"{-# LANGUAGE QuantifiedConstraints #-}"
  ,"{-# LANGUAGE RequiredTypeArguments #-}"
  ,"{-# LANGUAGE UndecidableInstances #-}"
  ,"module " ++ name
  ,"  ( module M"
  ,"  , SIMD (horizontalFold)"
  ,"  , SIMDElement"
  ,"  , broadcast"
  ,"  , liftSIMD"
  ,"  , liftSIMD2"
  ,"  , selectSIMD"
  ,"  , SIMDEq"
  ,"  , (==.)"
  ,"  , (/=.)"
  ,"  , SIMDOrd"
  ,"  , (<.)"
  ,"  , (<=.)"
  ,"  , (>.)"
  ,"  , (>=.)"
  ,"  , SIMDNum"
  ,"  , SIMDFractional"
  ,"  , SIMDFloating"
  ,"  , SIMDBoolean"
  ,"  , SIMDBits"
  ,"  , SIMDMinMax"
  ,"  , SIMDFMA"
  ,"  , SIMDSemigroup"
  ,"  , SIMDMonoid"
  ,"  , SIMDEnumFromZero"
  ,"  , SIMDPrim"
  ,"  , SIMDStorable"
  ,"  , UnaryShuffle"
  ,"  , BinaryShuffle"
  ] ++
  ["  , unaryShuffle" ++ x | x <- properVecTypes] ++
  ["  , binaryShuffle" ++ x | x <- properVecTypes] ++
  ["  , unaryShuffleWith" ++ x | x <- properVecTypes] ++
  ["  , binaryShuffleWith" ++ x | x <- properVecTypes] ++
  ["  ) where"
  ,"import           Data.Bits (Bits)"
  ,"import           Data.Coerce (coerce)"
  ,"import           Data.Complex"
  ,"import           Data.Default (Default)"
  ,"import           Data.Functor.Identity"
  ,"import           Data.Int"
  ,"import           Data.Primitive"
  ,"import           Data.Proxy (Proxy)"
  ,"import           Data.Semigroup"
  ,"import           Data.Simdy.Internal.Bits (Boolean, BitShift)"
  ,"import           Data.Simdy.Internal.Class hiding (broadcast, liftSIMD, liftSIMD2)"
  ,"import qualified Data.Simdy.Internal.Class as I"
  ,"import           Data.Simdy.Internal.Shuffle"
  ] ++ imports ++
  -- ["-- import qualified Data.Vector.Unboxed as VU"] ++
  ["import           Data.Word"
  ,"import           Foreign.Storable"
  ,"import           Prelude hiding (not, (==), (/=), (<), (<=), (>), (>=))"
  ,""
  ,"-- | Constraint on element types that can be stored in SIMD vectors"
  ,"-- (e.g. 'Int32', 'Float', 'Double')."
  ,"--"
  ,"-- An instance of 'SIMDElement' supports basic SIMD operations (pack\\/unpack, broadcast, select, split\\/join and shuffle)."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Pack" ++ x <+> x ++ " a" | x <- properVecTypes] ++
    ["Broadcast " ++ x  ++ " a" | x <- properVecTypes] ++
    ["SplitShortVector " ++ x  ++ " a" | x <- properVecTypes] ++
    ["SelectableF " ++ x  ++ " a" | x <- properVecTypes] ++
    ["forall indices. UnaryShuffle indices " ++ x  ++ " => UnaryShuffleT indices " ++ x ++ " a" | x <- {- "Identity" : -} properVecTypes] ++
    ["forall indices. BinaryShuffle indices " ++ x  ++ " => BinaryShuffleT indices " ++ x ++ " a" | x <- {- "Identity" : -} properVecTypes]
   ) ++ "\n      ) => SIMDElement a"
  ] ++ ["instance SIMDElement " ++ a | a <- ["Bool"] ++ intishTypes ++ ["Float","Double"]] ++
  ["instance SIMDElement a => SIMDElement (Sum a)"
  ,"instance SIMDElement a => SIMDElement (Product a)"
  ,"instance SIMDElement a => SIMDElement (Min a)"
  ,"instance SIMDElement a => SIMDElement (Max a)"
  ,"instance SIMDElement a => SIMDElement (IEEEMin a)"
  ,"instance SIMDElement a => SIMDElement (IEEEMax a)"
  ,"instance SIMDElement a => SIMDElement (MinimumNumber a)"
  ,"instance SIMDElement a => SIMDElement (MaximumNumber a)"
  ,"instance SIMDElement All"
  ,"instance SIMDElement Any"
  ,"instance SIMDElement a => SIMDElement (Complex a)"
  ,"instance (Default a, SIMDElement a) => SIMDElement (Maybe a)"
  ,"instance SIMDElement ()"
  ,"instance (SIMDElement a0, SIMDElement a1) => SIMDElement (a0, a1)"
  ,"instance (SIMDElement a0, SIMDElement a1, SIMDElement a2) => SIMDElement (a0, a1, a2)"
  ,"instance (SIMDElement a0, SIMDElement a1, SIMDElement a2, SIMDElement a3) => SIMDElement (a0, a1, a2, a3)"
  ,"instance (SIMDElement a0, SIMDElement a1, SIMDElement a2, SIMDElement a3, SIMDElement a4) => SIMDElement (a0, a1, a2, a3, a4)"
  ,"instance (SIMDElement a0, SIMDElement a1, SIMDElement a2, SIMDElement a3, SIMDElement a4, SIMDElement a5) => SIMDElement (a0, a1, a2, a3, a4, a5)"
  ,""
  ,"-- | Constraint for element types that support lane-wise equality comparison."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDEq' a)@ implies @'Equatable' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Eq a", "SIMDElement a"] ++
    ["EquatableF " ++ x  ++ " a" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDEq a"
  ] ++ ["instance SIMDEq " ++ a | a <- intishTypes ++ ["Float","Double","Bool"]] ++
  ["instance SIMDEq ()"
  ,"instance (SIMDEq a0, SIMDEq a1) => SIMDEq (a0, a1)"
  ,"instance (SIMDEq a0, SIMDEq a1, SIMDEq a2) => SIMDEq (a0, a1, a2)"
  ,"instance (SIMDEq a0, SIMDEq a1, SIMDEq a2, SIMDEq a3) => SIMDEq (a0, a1, a2, a3)"
  ,"instance (SIMDEq a0, SIMDEq a1, SIMDEq a2, SIMDEq a3, SIMDEq a4) => SIMDEq (a0, a1, a2, a3, a4)"
  ,"instance (SIMDEq a0, SIMDEq a1, SIMDEq a2, SIMDEq a3, SIMDEq a4, SIMDEq a5) => SIMDEq (a0, a1, a2, a3, a4, a5)"
  ,""
  ,"-- | Constraint for element types that support lane-wise ordering comparison."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDOrd' a)@ implies @'Ordered' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Ord a", "SIMDEq a"] ++
    ["OrderedF " ++ x  ++ " a" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDOrd a"
  ] ++ ["instance SIMDOrd " ++ a | a <- intishTypes ++ ["Float","Double"]] ++
  [""
  ,"-- | Constraint for element types that support lane-wise arithmetic ('Num')."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDNum' a)@ implies @'Num' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Num a", "SIMDElement a"] ++
    ["NumF " ++ x  ++ " a" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDNum a"
  ] ++ ["instance SIMDNum " ++ a | a <- intishTypes ++ ["Float","Double"]] ++
  ["-- instance (RealFloat a, SIMDNum a) => SIMDNum (Complex a)"
  ,""
  ,"-- | Constraint for element types that support lane-wise 'Fractional' operations."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDFractional' a)@ implies @'Fractional' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Fractional a", "SIMDNum a"] ++
    ["FractionalF " ++ x  ++ " a" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDFractional a"
  ,"instance SIMDFractional Float"
  ,"instance SIMDFractional Double"
  ,"-- instance (RealFloat a, SIMDFractional a) => SIMDFractional (Complex a)"
  ,""
  ,"-- | Constraint for element types that support lane-wise 'Floating' operations."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDFloating' a)@ implies @'Floating' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Floating a", "SIMDFractional a"] ++
    ["FloatingF " ++ x  ++ " a" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDFloating a"
  ,"instance SIMDFloating Float"
  ,"instance SIMDFloating Double"
  ,"-- instance (RealFloat a, SIMDFloating a) => SIMDFloating (Complex a)"
  ,""
  ,"-- | Constraint for element types that support lane-wise bitwise logic ('Boolean')."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDBoolean' a)@ implies @'Boolean' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Bits a", "Boolean a", "SIMDElement a"] ++
    ["Boolean (" ++ x  ++ " a)" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDBoolean a"
  ] ++ ["instance SIMDBoolean " ++ a | a <- "Bool" : intishTypes] ++
  [""
  ,"-- | Constraint for element types that support lane-wise bit shifts ('BitShift')."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDBits' a)@ implies @'BitShift' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Bits a", "BitShift a", "SIMDBoolean a"] ++
    ["BitShift (" ++ x  ++ " a)" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDBits a"
  ] ++ ["instance SIMDBits " ++ a | a <- intishTypes] ++
  [""
  ,"-- | Constraint for element types that support lane-wise 'MinMax'."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDMinMax' a)@ implies @'MinMax' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["MinMax a", "SIMDElement a"] ++
    ["MinMax (" ++ x  ++ " a)" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDMinMax a"
  ] ++ ["instance SIMDMinMax " ++ a | a <- intishTypes ++ ["Float","Double"]] ++
  [""
  ,"-- | Constraint for element types that support lane-wise FMA in SIMD vectors."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDFMA' a)@ implies @'FusedMultiplyAdd' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["FusedMultiplyAdd a", "SIMDNum a"] ++
    ["FusedMultiplyAdd (" ++ x  ++ " a)" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDFMA a"
  ,"instance HasFMA => SIMDFMA Float"
  ,"instance HasFMA => SIMDFMA Double"
  ,""
  ,"-- | Constraint for element types whose 'Semigroup' operation can be applied lane-wise."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDSemigroup' a)@ implies @'Semigroup' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Semigroup a", "SIMDElement a"] ++
    ["Semigroup (" ++ x  ++ " a)" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDSemigroup a"
  ,"instance SIMDNum a => SIMDSemigroup (Sum a)"
  ,"instance SIMDNum a => SIMDSemigroup (Product a)"
  ,"instance (Ord a, SIMDMinMax a, MinMaxIsCompatibleWithOrd a) => SIMDSemigroup (Min a)"
  ,"instance (Ord a, SIMDMinMax a, MinMaxIsCompatibleWithOrd a) => SIMDSemigroup (Max a)"
  ,"instance SIMDMinMax a => SIMDSemigroup (IEEEMin a)"
  ,"instance SIMDMinMax a => SIMDSemigroup (IEEEMax a)"
  ,"instance SIMDMinMax a => SIMDSemigroup (MinimumNumber a)"
  ,"instance SIMDMinMax a => SIMDSemigroup (MaximumNumber a)"
  ,"instance SIMDSemigroup All"
  ,"instance SIMDSemigroup Any"
  ,"instance SIMDSemigroup ()"
  ,"instance (SIMDSemigroup a0, SIMDSemigroup a1) => SIMDSemigroup (a0, a1)"
  ,"instance (SIMDSemigroup a0, SIMDSemigroup a1, SIMDSemigroup a2) => SIMDSemigroup (a0, a1, a2)"
  ,"instance (SIMDSemigroup a0, SIMDSemigroup a1, SIMDSemigroup a2, SIMDSemigroup a3) => SIMDSemigroup (a0, a1, a2, a3)"
  ,"instance (SIMDSemigroup a0, SIMDSemigroup a1, SIMDSemigroup a2, SIMDSemigroup a3, SIMDSemigroup a4) => SIMDSemigroup (a0, a1, a2, a3, a4)"
  ,""
  ,"-- | Constraint for element types whose 'Monoid' operation can be applied lane-wise."
  ,"--"
  ,"-- @('SIMD' x, 'SIMDMonoid' a)@ implies @'Monoid' (x a)@."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Monoid a", "SIMDSemigroup a"] ++
    ["Monoid (" ++ x  ++ " a)" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDMonoid a"
  ,"instance SIMDNum a => SIMDMonoid (Sum a)"
  ,"instance SIMDNum a => SIMDMonoid (Product a)"
  ,"instance (Ord a, Bounded a, SIMDMinMax a, MinMaxIsCompatibleWithOrd a) => SIMDMonoid (Min a)"
  ,"instance (Ord a, Bounded a, SIMDMinMax a, MinMaxIsCompatibleWithOrd a) => SIMDMonoid (Max a)"
  ,"instance SIMDMonoid All"
  ,"instance SIMDMonoid Any"
  ,"instance SIMDMonoid ()"
  ,"instance (SIMDMonoid a0, SIMDMonoid a1) => SIMDMonoid (a0, a1)"
  ,"instance (SIMDMonoid a0, SIMDMonoid a1, SIMDMonoid a2) => SIMDMonoid (a0, a1, a2)"
  ,"instance (SIMDMonoid a0, SIMDMonoid a1, SIMDMonoid a2, SIMDMonoid a3) => SIMDMonoid (a0, a1, a2, a3)"
  ,"instance (SIMDMonoid a0, SIMDMonoid a1, SIMDMonoid a2, SIMDMonoid a3, SIMDMonoid a4) => SIMDMonoid (a0, a1, a2, a3, a4)"
  ,""
  ,"-- | Constraint for element types that support generating @[0, 1, 2, ...]@ vectors"
  ,"-- (used by @indexed@, @enumFromN@ and related functions)."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Num a", "SIMDElement a"] ++
    ["EnumFromZero " ++ x  ++ " a" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDEnumFromZero a"
  ] ++ ["instance SIMDEnumFromZero " ++ a | a <- intishTypes ++ ["Float","Double"]] ++
  [""
  ,"-- | Constraint for element types that support reading\\/writing via 'Data.Primitive.Prim'."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Prim a", "SIMDElement a"] ++
    ["MultiPrim " ++ x  ++ " a" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDPrim a"
  ] ++ ["instance SIMDPrim " ++ a | a <- intishTypes ++ ["Float","Double"]] ++
  [""
  ,"-- | Constraint for element types that support reading\\/writing via 'Foreign.Storable.Storable'."
  ,"class ( " ++ List.intercalate "\n      , "
   (["Storable a", "SIMDElement a"] ++
    ["MultiStorable " ++ x  ++ " a" | x <- properVecTypes]
   ) ++ "\n      ) => SIMDStorable a"
  ] ++ ["instance SIMDStorable " ++ a | a <- intishTypes ++ ["Float","Double"]] ++
  [""
  ,"-- | SIMD vector types. @SIMD x@ implies that @x@"
  ,"-- supports broadcasting, element-wise lifting, comparison, arithmetic, etc."
  ,"class ( KnownSIMDLength x"
  ,"      , LiftConstructor x"
  ,"      , BooleanReduction x"
  ,"      , PackMask x"
  ,"      , forall a. SIMDElement a => Broadcast x a"
  ,"      , forall a b. (SIMDElement a, SIMDElement b) => LiftSIMD x a b"
  ,"      , forall a b c. (SIMDElement a, SIMDElement b, SIMDElement c) => LiftSIMD2 x a b c"
  ,"      , forall a. MaskIsLiftedBool x a"
  ,"      , forall a. SIMDElement a => Selectable (x a)"
  ,"      , forall a. SIMDElement a => LiftMaybe x a"
  ,"      , forall a. SIMDEq a => Equatable (x a)"
  ,"      , forall a. SIMDOrd a => Ordered (x a)"
  ,"      , forall a. SIMDNum a => Num (x a)"
  ,"      , forall a. SIMDFractional a => Fractional (x a)"
  ,"      , forall a. SIMDFloating a => Floating (x a)"
  ,"      , forall a. SIMDBoolean a => Boolean (x a)"
  ,"      , forall a. SIMDBits a => BitShift (x a)"
  ,"      , forall a. SIMDMinMax a => MinMax (x a)"
  ,"      , forall a. SIMDFMA a => FusedMultiplyAdd (x a)"
  ,"      , forall a. SIMDSemigroup a => Semigroup (x a)"
  ,"      , forall a. SIMDMonoid a => Monoid (x a)"
  ,"      , forall a. SIMDEnumFromZero a => EnumFromZero_ x a"
  ,"      , forall a. SIMDEnumFromZero a => NumF x a"
  ,"      , forall a. SIMDPrim a => MultiPrim x a"
  ,"      , forall a. SIMDStorable a => MultiStorable x a"
  ,"      , forall indices a. (SIMDElement a, UnaryShuffle indices x) => UnaryShuffleT indices x a"
  ,"      , forall indices a. (SIMDElement a, BinaryShuffle indices x) => BinaryShuffleT indices x a"
  ,"      ) => SIMD x where"
  ,"  -- | Reduce all lanes of a SIMD vector using a binary combining function."
  ,"  -- The function is applied via recursive halving (splitting the vector in half"
  ,"  -- and combining until a scalar remains)."
  ,"  horizontalFold :: SIMDElement a => (forall xx. SIMD xx => xx a -> xx a -> xx a) -> x a -> a"
  ,"instance SIMD Identity where"
  ,"  horizontalFold _ = runIdentity"
  ,"  {-# INLINE horizontalFold #-}"
  ,"instance SIMD X2 where"
  ,"  horizontalFold op !v = case splitShortVector v of (low, high) -> runIdentity (op low high)"
  ,"  {-# INLINE horizontalFold #-}"
  ] ++ concat [
    ["instance SIMD " ++ x ++ " where"
    ,"  horizontalFold op !v = case splitShortVector v of (low, high) -> horizontalFold op (op low high)"
    ,"  {-# INLINE horizontalFold #-}"
    ] | x <- properVecTypes List.\\ ["X2"]] ++
  [""
  ,"-- | Create a SIMD vector with all lanes set to the same value."
  ,"--"
  ,"-- Conceptually, @'broadcast' x = mkX/N/ x x x ... x@."
  ,"broadcast :: (SIMD x, SIMDElement a) => a -> x a"
  ,"broadcast = I.broadcast"
  ,"{-# INLINE broadcast #-}"
  ,""
  ,"-- | Apply a scalar function element-wise to a SIMD vector."
  ,"--"
  ,"-- In general, the resulting function does not use SIMD instructions."
  ,"liftSIMD :: (SIMD x, SIMDElement a, SIMDElement b) => (a -> b) -> x a -> x b"
  ,"liftSIMD = I.liftSIMD"
  ,"{-# INLINE [1] liftSIMD #-}"
  ,""
  ,"-- | Apply a binary scalar function element-wise to two SIMD vectors."
  ,"--"
  ,"-- In general, the resulting function does not use SIMD instructions."
  ,"liftSIMD2 :: (SIMD x, SIMDElement a, SIMDElement b, SIMDElement c) => (a -> b -> c) -> x a -> x b -> x c"
  ,"liftSIMD2 = I.liftSIMD2"
  ,"{-# INLINE [1] liftSIMD2 #-}"
  ,""
  ,"-- | Lane-wise conditional selection"
  ,"--"
  ,"-- @selectSIMD mask trueVec falseVec@ picks lanes from @trueVec@ where"
  ,"-- the mask is true and from @falseVec@ where it is false."
  ,"selectSIMD :: (SIMD x, SIMDElement a)"
  ,"           => x Bool -- ^ condition"
  ,"           -> x a -- ^ then-expression"
  ,"           -> x a -- ^ else-expression"
  ,"           -> x a"
  ,"selectSIMD = select"
  ,"{-# INLINE selectSIMD #-}"
  ,""
  ,"infix 4 ==., /=."
  ,""
  ,"(==.) :: (SIMD x, SIMDEq a) => x a -> x a -> x Bool"
  ,"(==.) = (==)"
  ,"{-# INLINE (==.) #-}"
  ,""
  ,"(/=.) :: (SIMD x, SIMDEq a) => x a -> x a -> x Bool"
  ,"(/=.) = (/=)"
  ,"{-# INLINE (/=.) #-}"
  ,""
  ,"infix 4 <., <=., >., >=."
  ,""
  ,"(<.) :: (SIMD x, SIMDOrd a) => x a -> x a -> x Bool"
  ,"(<.) = (<)"
  ,"{-# INLINE (<.) #-}"
  ,""
  ,"(<=.) :: (SIMD x, SIMDOrd a) => x a -> x a -> x Bool"
  ,"(<=.) = (<=)"
  ,"{-# INLINE (<=.) #-}"
  ,""
  ,"(>.) :: (SIMD x, SIMDOrd a) => x a -> x a -> x Bool"
  ,"(>.) = (>)"
  ,"{-# INLINE (>.) #-}"
  ,""
  ,"(>=.) :: (SIMD x, SIMDOrd a) => x a -> x a -> x Bool"
  ,"(>=.) = (>=)"
  ,"{-# INLINE (>=.) #-}"
  ,""
  ,"-- | @UnaryShuffle indices x@ says that @indices@ is a valid unary shuffle for"
  ,"-- the vector type @x@, for every element type supported by the backend."
  ,"--"
  ,"-- Together with 'SIMDElement' it implies @'UnaryShuffleT' indices x a@ for any"
  ,"-- element type @a@; see the superclasses of 'SIMDElement' and 'SIMD'."
  ,"type UnaryShuffle indices x"
  ,"  = ( " ++ List.intercalate "\n    , "
   ("UnaryShuffleFor x indices" : ["UnaryShuffleT indices x " ++ a | a <- intishTypes ++ ["Float","Double","Bool","()"]])
    ++ "\n    )"
  ,""
  ,"-- | @BinaryShuffle indices x@ says that @indices@ is a valid binary shuffle for"
  ,"-- the vector type @x@, for every element type supported by the backend."
  ,"--"
  ,"-- See 'UnaryShuffle'."
  ,"type BinaryShuffle indices x"
  ,"  = ( " ++ List.intercalate "\n    , "
   ("BinaryShuffleFor x indices" : ["BinaryShuffleT indices x " ++ a | a <- intishTypes ++ ["Float","Double","Bool","()"]])
    ++ "\n    )"
  ,""
  ] ++ concat (List.intersperse [""] $
    [["-- | Rearrange the " ++ show n ++ " lanes of a vector. The type-level tuple @t@ gives,"
    ,"-- for each output lane, the index (@0.." ++ show (n-1) ++ "@) of the input lane to take."
    ,"unaryShuffle" ++ x ++ " :: " ++ x ++ " a -> forall t -> UnaryShuffleT (Tuple" ++ show n ++ "ToList t) " ++ x ++ " a => " ++ x ++ " a"
    ,"unaryShuffle" ++ x ++ " v t = unaryShuffle @(Tuple" ++ show n ++ "ToList t) v"
    ,"{-# INLINE unaryShuffle" ++ x ++ " #-}"
    ] | (x,n) <- zip properVecTypes [2,4,8,16,32,64]] ++
    [["-- | Select lanes from the concatenation of two " ++ show n ++ "-lane vectors. The type-level"
    ,"-- tuple @t@ gives, for each output lane, an index: @0.." ++ show (n-1) ++ "@ refers to the first"
    ,"-- vector and @" ++ show n ++ ".." ++ show (2*n-1) ++ "@ to the second."
    ,"binaryShuffle" ++ x ++ " :: " ++ x ++ " a -> " ++ x ++ " a -> forall t -> BinaryShuffleT (Tuple" ++ show n ++ "ToList t) " ++ x ++ " a => " ++ x ++ " a"
    ,"binaryShuffle" ++ x ++ " u v t = binaryShuffle @(Tuple" ++ show n ++ "ToList t) u v"
    ,"{-# INLINE binaryShuffle" ++ x ++ " #-}"
    ] | (x,n) <- zip properVecTypes [2,4,8,16,32,64]]) ++
  [""] ++
  concat (List.intersperse [""] $
    [["-- | Rearrange the " ++ show n ++ " lanes of a vector. The indices are given by a function"
    ,"-- that maps a tuple of input-lane proxies to a tuple of output-lane proxies."
    ,"-- The function is never called; only its type is used."
    ,"unaryShuffleWith" ++ x ++ " :: forall " ++ spaceSep ["i" ++ show i | i <- [0..n-1]] ++ " a. UnaryShuffleT '[" ++ commaSep ["i" ++ show i | i <- [0..n-1]] ++ "] " ++ x ++ " a => ((" ++ commaSep ["Proxy " ++ show i | i <- [0..n-1]] ++ ") -> (" ++ commaSep ["Proxy i" ++ show i | i <- [0..n-1]] ++ ")) -> " ++ x ++ " a -> " ++ x ++ " a"
    ,"unaryShuffleWith" ++ x ++ " _ = unaryShuffle @'[" ++ commaSep ["i" ++ show i | i <- [0..n-1]] ++ "]"
    ,"{-# INLINE unaryShuffleWith" ++ x ++ " #-}"
    ] | (x,n) <- zip properVecTypes [2,4,8,16,32,64]] ++
    [["-- | Select lanes from the concatenation of two " ++ show n ++ "-lane vectors. The indices are"
    ,"-- given by a function that takes the lane proxies of the first and second vectors"
    ,"-- and returns a tuple of output-lane proxies."
    ,"-- The function is never called; only its type is used."
    ,"binaryShuffleWith" ++ x ++ " :: forall " ++ spaceSep ["i" ++ show i | i <- [0..n-1]] ++ " a. BinaryShuffleT '[" ++ commaSep ["i" ++ show i | i <- [0..n-1]] ++ "] " ++ x ++ " a => ((" ++ commaSep ["Proxy " ++ show i | i <- [0..n-1]] ++ ") -> (" ++ commaSep ["Proxy " ++ show i | i <- [n..2*n-1]] ++ ") -> (" ++ commaSep ["Proxy i" ++ show i | i <- [0..n-1]] ++ ")) -> " ++ x ++ " a -> " ++ x ++ " a -> " ++ x ++ " a"
    ,"binaryShuffleWith" ++ x ++ " _ = binaryShuffle @'[" ++ commaSep ["i" ++ show i | i <- [0..n-1]] ++ "]"
    ,"{-# INLINE binaryShuffleWith" ++ x ++ " #-}"
    ] | (x,n) <- zip properVecTypes [2,4,8,16,32,64]]) ++
  [""
  ,"{-# RULES"] ++
  do
    (n,f) <- [("Sum","mkSum")
             ,("getSum","getSum'")
             ,("Product","mkProduct")
             ,("getProduct","getProduct'")
             ,("Min","mkMin")
             ,("getMin","getMin'")
             ,("Max","mkMax")
             ,("getMax","getMax'")
             ,("IEEEMin","mkIEEEMin")
             ,("getIEEEMin","getIEEEMin'")
             ,("IEEEMax","mkIEEEMax")
             ,("getIEEEMax","getIEEEMax'")
             ,("MinimumNumber","mkMinimumNumber")
             ,("getMinimumNumber","getMinimumNumber'")
             ,("MaximumNumber","mkMaximumNumber")
             ,("getMaximumNumber","getMaximumNumber'")
             ,("All","mkAll")
             ,("getAll","getAll'")
             ,("Any","mkAny")
             ,("getAny","getAny'")
             ]
    x <- properVecTypes
    ["\"liftSIMD/" ++ n ++ "/" ++ x ++ "\"","  liftSIMD coerce = " ++ f ++ " @" ++ x]
  ++ do
    (n,lhs,rhs) <- [("Complex","(:+)","mkComplex")
                   ,("(,)","(,)","mkTuple2")
                   ]
    x <- properVecTypes
    ["\"liftSIMD2/" ++ n ++ "/" ++ x ++ "\"","  liftSIMD2 " ++ lhs ++ " = " ++ rhs ++ " @" ++ x]
  ++ ["  #-}"]

main :: IO ()
main = do
  writeFile "src-no-simd/Data/Simdy/Internal/NoSIMD.hs" $ genMod "Data.Simdy.Internal.NoSIMD"
    ["import           Data.Simdy.Internal.NoSIMD.HalfVector ()"
    ,"import           Data.Simdy.Internal.NoSIMD.X16 as M"
    ,"import           Data.Simdy.Internal.NoSIMD.X2 as M"
    ,"import           Data.Simdy.Internal.NoSIMD.X32 as M"
    ,"import           Data.Simdy.Internal.NoSIMD.X4 as M"
    ,"import           Data.Simdy.Internal.NoSIMD.X64 as M"
    ,"import           Data.Simdy.Internal.NoSIMD.X8 as M"
    ]
    "{-|\n\
    \This module contains types and classes that do not use SIMD primitives.\n\
    \\n\
    \In general, the types and classes exported from this module are not compatible with other modules with different vector lengths (i.e. \"Data.Simdy.Internal.VL128\", \"Data.Simdy.Internal.VL256\", \"Data.Simdy.Internal.VL512\").\n\
    \-}"
  writeFile "src-vl128/Data/Simdy/Internal/VL128.hs" $ genMod "Data.Simdy.Internal.VL128"
    ["import           Data.Simdy.Internal.VL128.HalfVector ()"
    ,"import           Data.Simdy.Internal.VL128.X16 as M"
    ,"import           Data.Simdy.Internal.VL128.X2 as M"
    ,"import           Data.Simdy.Internal.VL128.X32 as M"
    ,"import           Data.Simdy.Internal.VL128.X4 as M"
    ,"import           Data.Simdy.Internal.VL128.X64 as M"
    ,"import           Data.Simdy.Internal.VL128.X8 as M"
    ]
    "{-|\n\
    \This module contains types and classes that use 128-bit vectors (x86 SSE, Arm NEON).\n\
    \\n\
    \In general, the types and classes exported from this module are not compatible with other modules with different vector lengths (i.e. \"Data.Simdy.Internal.NoSIMD\", \"Data.Simdy.Internal.VL256\", \"Data.Simdy.Internal.VL512\").\n\
    \-}"
  writeFile "src-vl256/Data/Simdy/Internal/VL256.hs" $ genMod "Data.Simdy.Internal.VL256"
    ["import           Data.Simdy.Internal.VL128 as M (X2 (..))"
    ,"import           Data.Simdy.Internal.VL256.HalfVector ()"
    ,"import           Data.Simdy.Internal.VL256.X16 as M"
    ,"import           Data.Simdy.Internal.VL256.X32 as M"
    ,"import           Data.Simdy.Internal.VL256.X4 as M"
    ,"import           Data.Simdy.Internal.VL256.X64 as M"
    ,"import           Data.Simdy.Internal.VL256.X8 as M"
    ]
    "{-|\n\
    \This module contains types and classes that use 256-bit vectors (x86 AVX/AVX2).\n\
    \\n\
    \In general, the types and classes exported from this module are not compatible with other modules with different vector lengths (i.e. \"Data.Simdy.Internal.NoSIMD\", \"Data.Simdy.Internal.VL128\", \"Data.Simdy.Internal.VL512\").\n\
    \-}"
  writeFile "src-vl512/Data/Simdy/Internal/VL512.hs" $ genMod "Data.Simdy.Internal.VL512"
    ["import           Data.Simdy.Internal.VL128 as M (X2 (..))"
    ,"import           Data.Simdy.Internal.VL256 as M (X4 (..))"
    ,"import           Data.Simdy.Internal.VL512.HalfVector ()"
    ,"import           Data.Simdy.Internal.VL512.X16 as M"
    ,"import           Data.Simdy.Internal.VL512.X32 as M"
    ,"import           Data.Simdy.Internal.VL512.X64 as M"
    ,"import           Data.Simdy.Internal.VL512.X8 as M"
    ]
    "{-|\n\
    \This module contains types and classes that use 512-bit vectors (x86 AVX-512).\n\
    \\n\
    \In general, the types and classes exported from this module are not compatible with other modules with different vector lengths (i.e. \"Data.Simdy.Internal.NoSIMD\", \"Data.Simdy.Internal.VL128\", \"Data.Simdy.Internal.VL256\").\n\
    \-}"
