{-# LANGUAGE MagicHash #-}

-- | Like 'Data.IntSet' but for 'Word'.
module Data.WordSet
  ( WordSet,
    Key,

    -- * Construction
    empty,
    singleton,
    fromList,
    fromAscList,

    -- * Insertion
    insert,

    -- * Deletion
    delete,

    -- * Query
    member,
    notMember,
    null,
    size,
    isSubsetOf,
    isProperSubsetOf,
    disjoint,

    -- * Combine
    union,
    difference,
    (\\),
    intersection,

    -- * Filter
    filter,
    partition,

    -- * Conversion
    toAscList
  )
where

import Data.Bifunctor (bimap)
import Data.Function (on)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import GHC.Exts (int2Word#, word2Int#)
import GHC.Int (Int (I#))
import GHC.Word (Word (W#))
import Prelude hiding (filter, null)

newtype WordSet = WordSet {unWordSet :: IntSet}
  deriving (Show)

type Key = Word

empty :: WordSet
empty = WordSet IntSet.empty

singleton :: Key -> WordSet
singleton = WordSet . IntSet.singleton . word2Int

fromList :: [Key] -> WordSet
fromList = WordSet . IntSet.fromList . map word2Int

-- WARNING: All keys must either be in the range [0 .. 2^63 - 1] or
-- [2^63 .. 2^64 - 1]. Mixing keys from these two ranges will case problems, as
-- Word-based and Int-based orderings diverge.
fromAscList :: [Key] -> WordSet
fromAscList = WordSet . IntSet.fromAscList . map word2Int

-- WARNING: All keys must either be in the range [0 .. 2^63 - 1] or
-- [2^63 .. 2^64 - 1]. Mixing keys from these two ranges will case problems, as
-- Word-based and Int-based orderings diverge.
toAscList :: WordSet -> [Key]
toAscList = map int2Word . IntSet.toAscList . unWordSet

insert :: Key -> WordSet -> WordSet
insert k set = WordSet (IntSet.insert (word2Int k) (unWordSet set))

delete :: Key -> WordSet -> WordSet
delete k set = WordSet (IntSet.delete (word2Int k) (unWordSet set))

member :: Key -> WordSet -> Bool
member k set = IntSet.member (word2Int k) (unWordSet set)

notMember :: Key -> WordSet -> Bool
notMember k set = IntSet.notMember (word2Int k) (unWordSet set)

null :: WordSet -> Bool
null = IntSet.null . unWordSet

size :: WordSet -> Int
size = IntSet.size . unWordSet

isSubsetOf :: WordSet -> WordSet -> Bool
isSubsetOf = IntSet.isSubsetOf `on` unWordSet

isProperSubsetOf :: WordSet -> WordSet -> Bool
isProperSubsetOf = IntSet.isProperSubsetOf `on` unWordSet

disjoint :: WordSet -> WordSet -> Bool
disjoint = IntSet.disjoint `on` unWordSet

union :: WordSet -> WordSet -> WordSet
union s1 s2 = WordSet (IntSet.union (unWordSet s1) (unWordSet s2))

difference :: WordSet -> WordSet -> WordSet
difference s1 s2 = WordSet (IntSet.difference (unWordSet s1) (unWordSet s2))

(\\) :: WordSet -> WordSet -> WordSet
(\\) = difference
{-# INLINE (\\) #-}

intersection :: WordSet -> WordSet -> WordSet
intersection s1 s2 = WordSet (IntSet.intersection (unWordSet s1) (unWordSet s2))

filter :: (Word -> Bool) -> WordSet -> WordSet
filter f = WordSet . IntSet.filter (f . int2Word) . unWordSet

partition :: (Key -> Bool) -> WordSet -> (WordSet, WordSet)
partition f = bimap WordSet WordSet . IntSet.partition (f . int2Word) . unWordSet

-- TODO: Refactor somewhere permanent
-- | Lifted @'word2Int#'@.
word2Int :: Word -> Int
word2Int (W# w) = I# (word2Int# w)
{-# INLINE word2Int #-}

-- | Lifted @'int2Word#'@.
int2Word :: Int -> Word
int2Word (I# i) = W# (int2Word# i)
{-# INLINE int2Word #-}
