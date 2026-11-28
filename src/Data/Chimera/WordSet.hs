{-# LANGUAGE MagicHash #-}

-- | What chimera is for vector, this is for 'WordSet'.
module Data.Chimera.WordSet
  ( ChimeraWordSet,
    empty,
    member,
    toList,
    intersection,
    union,
    difference,
    filter,
    fromBitSet,
  )
where

import Control.Monad.Zip (mzipWith)
import Data.Bit (Bit, listBits)
import Data.Bits (countLeadingZeros, finiteBitSize)
import Data.Chimera (UChimera)
import Data.Foldable qualified as Foldable (toList)
import Data.Primitive.Array qualified as A
import Data.Vector.Unboxed (Vector)
import Data.WordSet (WordSet)
import Data.WordSet qualified as WordSet
import GHC.Exts (int2Word#)
import GHC.Int (Int (I#))
import GHC.Word (Word (W#))
import Unsafe.Coerce (unsafeCoerce)
import Prelude hiding (filter)

bits :: Int
bits = finiteBitSize (0 :: Word)

newtype ChimeraWordSet = ChimeraWordSet {unChimeraWordSet :: A.Array WordSet}
  deriving (Show)

toList :: ChimeraWordSet -> [Word]
toList = concatMap WordSet.toAscList . Foldable.toList . unChimeraWordSet

empty :: ChimeraWordSet
empty = ChimeraWordSet (A.arrayFromListN (bits + 1) (replicate (bits + 1) WordSet.empty))

member :: Word -> ChimeraWordSet -> Bool
member x (ChimeraWordSet arr) = WordSet.member x (arr `A.indexArray` index x)

intersection :: ChimeraWordSet -> ChimeraWordSet -> ChimeraWordSet
intersection (ChimeraWordSet a1) (ChimeraWordSet a2) =
  ChimeraWordSet (mzipWith WordSet.intersection a1 a2)

union :: ChimeraWordSet -> ChimeraWordSet -> ChimeraWordSet
union (ChimeraWordSet a1) (ChimeraWordSet a2) =
  ChimeraWordSet (mzipWith WordSet.union a1 a2)

difference :: ChimeraWordSet -> ChimeraWordSet -> ChimeraWordSet
difference (ChimeraWordSet a1) (ChimeraWordSet a2) =
  ChimeraWordSet (mzipWith WordSet.difference a1 a2)

filter :: (Word -> Bool) -> ChimeraWordSet -> ChimeraWordSet
filter f (ChimeraWordSet arr) = ChimeraWordSet (fmap (WordSet.filter f) arr)

fromBitSet :: UChimera Bit -> ChimeraWordSet
fromBitSet c =
  let offsets :: A.Array Word
      offsets = A.arrayFromListN (bits + 1) (1 : take bits (iterate (* 2) 1))
   in ChimeraWordSet $ mzipWith toWordSet (toBitArrays c) offsets

-- Need to use unsafeCoerce instead of coerce because the chimera package doesn't
-- export the 'Chimera' newtype constructor.
toBitArrays :: UChimera Bit -> A.Array (Vector Bit)
toBitArrays = unsafeCoerce

toWordSet :: Vector Bit -> Word -> WordSet
toWordSet vec offset = WordSet.fromAscList (map ((+ offset) . int2Word) (listBits vec))

index :: Word -> Int
index x = bits - countLeadingZeros x
{-# INLINE index #-}

-- TODO: Refactor somewhere permanent

-- | Lifted @'int2Word#'@.
int2Word :: Int -> Word
int2Word (I# i) = W# (int2Word# i)
{-# INLINE int2Word #-}
