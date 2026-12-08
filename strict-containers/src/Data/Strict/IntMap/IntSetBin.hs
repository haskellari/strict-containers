{-# LANGUAGE CPP             #-}
{-# LANGUAGE PatternSynonyms #-}
#if MIN_VERSION_containers(0,8,0)
{-# LANGUAGE ViewPatterns    #-}
#endif

-- | A view of "Data.IntSet.Internal"'s 'Bin' constructor that works with
-- every supported version of containers.
--
-- The IntMap code in "Data.Strict.IntMap.Autogen" is copied from
-- containers-0.7, and matches on the internals of the installed IntSet in
-- @withoutKeys@, @restrictKeys@, @keysSet@ and @fromSet@. Up to containers-0.7
-- an IntSet 'Bin' has separate prefix and mask fields (@Bin p m l r@). From
-- containers-0.8 it has a single 'Prefix' that is the shared prefix with the
-- mask bit set, the mask bit being its least significant set bit, which is
-- @p .|. m@ in the older representation.
--
-- This lives in its own module, rather than in the patched Autogen code,
-- so that the @COMPLETE@ pragma can name IntSet's 'Tip' and 'Nil'
-- unqualified; GHC < 9.2 cannot parse qualified names in that pragma.
module Data.Strict.IntMap.IntSetBin
  ( pattern IntSetBin
  ) where

import Data.IntSet.Internal (IntSet (..))
#if MIN_VERSION_containers(0,8,0)
import Data.Bits ((.&.), xor, (.|.))
import Data.IntSet.Internal.IntTreeCommons (Prefix (..))
#endif

-- | Matches and builds an IntSet 'Bin' using separate prefix and mask fields,
-- as in containers-0.7.
pattern IntSetBin :: Int -> Int -> IntSet -> IntSet -> IntSet
#if MIN_VERSION_containers(0,8,0)
pattern IntSetBin p m l r <- Bin (splitPrefix -> (p, m)) l r
  where IntSetBin p m l r = Bin (Prefix (p .|. m)) l r

splitPrefix :: Prefix -> (Int, Int)
splitPrefix (Prefix px) = (px `xor` m, m)
  where m = px .&. negate px
{-# INLINE splitPrefix #-}
#else
pattern IntSetBin p m l r = Bin p m l r
#endif
{-# COMPLETE IntSetBin, Tip, Nil #-}
