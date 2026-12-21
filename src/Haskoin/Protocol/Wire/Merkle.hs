{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Haskoin.Protocol.Wire.Merkle
-- Copyright   : No rights reserved
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The @merkleblock@ message of BIP 37: a block header with the partial
-- Merkle tree of the transactions that matched a Bloom filter, and the
-- builder of that tree, which a node runs to answer a peer that asked for a
-- filtered block.
module Haskoin.Protocol.Wire.Merkle
  ( FlagBits,
    PartialMerkleTree,
    MerkleBlock (..),
    buildPartialMerkle,
  )
where

import Control.DeepSeq
import Control.Monad (replicateM, when)
import Data.Bits
import Data.ByteString qualified as B
import Data.Hashable
import Data.Persist
import Data.Vector qualified as V
import Data.Word (Word32, Word8)
import GHC.Generics
import Haskoin.Block.Common
import Haskoin.Crypto.Hash
import Haskoin.Network.Common
import Haskoin.Transaction.Common

-- | Bits that are used to rebuild partial merkle tree transaction hash list.
type FlagBits = [Bool]

-- | Partial Merkle tree for a filtered block.
type PartialMerkleTree = [Hash256]

-- | Filtered block: a block with a partial Merkle tree that only includes the
-- transactions that pass a bloom filter that was negotiated.
--
-- __Equality.__ The flags are written as whole bytes, so a proof that
-- 'buildPartialMerkle' made with five flags is read back with eight. 'Eq'
-- and 'Hashable' compare the flags as the bytes that are written
-- (@encodeMerkleFlags@): a merkle block is equal to itself after it is
-- written and read, and two that are written as other bytes are not equal.
-- To drop the zero bits at the end before the comparison would not do: it
-- makes equal two proofs with another number of flag bytes, and
-- @extractMatches@ refuses one of the two.
data MerkleBlock = MerkleBlock
  { -- | block header
    header :: !BlockHeader,
    -- | total number of transactions in block
    txn :: !Word32,
    -- | hashes in depth-first order
    hashes :: !PartialMerkleTree,
    -- | bits to rebuild partial merkle tree
    flags :: !FlagBits
  }
  deriving (Show, Read, Generic, NFData)

instance Eq MerkleBlock where
  a == b = merkleBlockContent a == merkleBlockContent b

instance Hashable MerkleBlock where
  hashWithSalt salt = hashWithSalt salt . merkleBlockContent

-- | What a merkle block is written from: its fields, with the flags as
-- their bytes
merkleBlockContent :: MerkleBlock -> (BlockHeader, Word32, PartialMerkleTree, [Word8])
merkleBlockContent mb = (mb.header, mb.txn, mb.hashes, encodeMerkleFlags mb.flags)

-- | The parse fails for a merkle block that no verifier accepts because of
-- its size alone: more hashes than transactions, or more flag bytes than
-- @maxMerkleFlagBits@ allows. Both are refused by @ExtractMatches@ of
-- @CPartialMerkleTree@ in Bitcoin Core and Bitcoin Cash Node, the first as
-- such and the second as unused flag bits. Checking them here, before the
-- hashes and the flags are read, bounds the memory that a peer can make the
-- parser use. The flag bytes are kept packed and unpacked on demand.
instance Persist MerkleBlock where
  get = do
    header <- get
    ntx <- getLE @Word32
    VarInt hashCount <- get
    when (hashCount > maxListSize) $
      fail ("List count too large: " ++ show hashCount)
    when (hashCount > fromIntegral ntx) $
      fail $
        "Merkle block with more hashes than transactions: "
          ++ show hashCount
          ++ " hashes, "
          ++ show ntx
          ++ " transactions"
    hashes <- replicateM (fromIntegral hashCount) get
    VarInt flagCount <- get
    let maxBits = maxMerkleFlagBits (fromIntegral ntx) (fromIntegral hashCount)
    when (toInteger flagCount > (maxBits + 7) `div` 8) $
      fail $
        "Merkle block with more flag bytes than its tree can use: "
          ++ show flagCount
          ++ " bytes, at most "
          ++ show ((maxBits + 7) `div` 8)
    flagBytes <- getByteString (fromIntegral flagCount)
    -- The copy lets go of the message buffer. The list of bits is built when
    -- it is asked for.
    return $ MerkleBlock header ntx hashes (decodeMerkleFlags (B.unpack (B.copy flagBytes)))

  put (MerkleBlock h ntx hashes flags) = do
    put h
    putLE @Word32 ntx
    putVarIntList put hashes
    putVarIntList (put @Word8) (encodeMerkleFlags flags)

-- | Largest number of flag bits that a valid partial Merkle tree can use,
-- for a block of the given number of transactions and a proof of the given
-- number of hashes. A proof spends one flag bit on each tree node it visits.
-- Every node it visits lies on the path from the root to one of its hashes,
-- which has at most the tree height plus one nodes, and it cannot visit more
-- nodes than the tree has.
maxMerkleFlagBits ::
  -- | number of transactions in the block
  Integer ->
  -- | number of hashes in the proof
  Integer ->
  Integer
maxMerkleFlagBits ntx hashCount
  | ntx <= 0 || hashCount <= 0 = 0
  | otherwise = min (hashCount * (height + 1)) nodes
  where
    widths = takeWhile (> 1) (iterate (\w -> (w + 1) `div` 2) ntx)
    -- one level per width above one, and the root
    height = toInteger (length widths)
    nodes = sum widths + 1

-- | Unpack Merkle flags into 'FlagBits' structure. The least significant bit
-- of each byte comes first.
decodeMerkleFlags :: [Word8] -> FlagBits
decodeMerkleFlags = concatMap (\w -> map (testBit w) [0 .. 7])

-- | Pack Merkle flags from 'FlagBits'. The last byte is padded with zero bits.
encodeMerkleFlags :: FlagBits -> [Word8]
encodeMerkleFlags bs = map boolsToWord8 $ splitIn 8 bs

-- | Computes the height of a Merkle tree.
type MerkleLevels = [V.Vector Hash256]

-- | Build all levels of the Merkle tree over the given leaves, in linear
-- time. Also report whether some node combines two identical hashes, which
-- Bitcoin Core calls a mutated tree (CVE-2012-2459). The last node of an odd
-- level pairing with itself does not count as a duplicate.
merkleLevels :: [Hash256] -> (MerkleLevels, Bool)
merkleLevels leaves = go (V.fromList leaves) False []
  where
    go level mutated above
      | V.length level <= 1 = (reverse (level : above), mutated)
      | otherwise = go (V.fromList parents) (mutated || duplicated) (level : above)
      where
        count = V.length level
        pairs = [(level V.! i, level V.! min (i + 1) (count - 1)) | i <- [0, 2 .. count - 1]]
        parents = [doubleSHA256Pair l r | (l, r) <- pairs]
        duplicated = or [level V.! i == level V.! (i + 1) | i <- [0, 2 .. count - 2]]

-- | Build a partial Merkle tree. Provide a list of tuples with all transaction
-- hashes in the block, and whether the transaction is to be included in the
-- partial tree. Returns a flag bits structure and the computed partial Merkle
-- tree.
buildPartialMerkle ::
  -- | transaction hash and whether to include
  [(TxHash, Bool)] ->
  -- | flag bits and partial Merkle tree
  (FlagBits, PartialMerkleTree)
buildPartialMerkle [] = ([], [])
buildPartialMerkle txs = traverseAndBuild levels matches (length levels - 1) 0
  where
    (levels, _) = merkleLevels (map ((.get) . fst) txs)
    matches = matchLevels (map snd txs)

-- | For every level of the tree, whether each node has a matching transaction
-- somewhere below it. Shaped like the levels of 'merkleLevels'.
matchLevels :: [Bool] -> [V.Vector Bool]
matchLevels leafMatches = go (V.fromList leafMatches) []
  where
    go level above
      | V.length level <= 1 = reverse (level : above)
      | otherwise = go (V.fromList parents) (level : above)
      where
        count = V.length level
        parents = [level V.! i || level V.! min (i + 1) (count - 1) | i <- [0, 2 .. count - 1]]

-- | Depth-first walk that records the partial Merkle tree, like
-- @CPartialMerkleTree::TraverseAndBuild@ in Bitcoin Core. A node with no match
-- below it is stored as a single hash. A node with a match is descended into.
traverseAndBuild ::
  MerkleLevels -> [V.Vector Bool] -> Int -> Int -> (FlagBits, PartialMerkleTree)
traverseAndBuild levels matches height pos
  | height == 0 || not match = ([match], [node])
  | otherwise = (match : leftBits ++ rightBits, leftHashes ++ rightHashes)
  where
    match = (matches !! height) V.! pos
    node = (levels !! height) V.! pos
    (leftBits, leftHashes) = traverseAndBuild levels matches (height - 1) (pos * 2)
    (rightBits, rightHashes)
      | pos * 2 + 1 < V.length (levels !! (height - 1)) =
          traverseAndBuild levels matches (height - 1) (pos * 2 + 1)
      | otherwise = ([], [])

-- | Helper function to split a list in chunks 'Int' length. Last chunk may be
-- smaller. A chunk length below one gives the whole list as one chunk.
splitIn :: Int -> [a] -> [[a]]
splitIn _ [] = []
splitIn c xs
  | c < 1 = [xs]
  | otherwise = xs1 : splitIn c xs2
  where
    (xs1, xs2) = splitAt c xs

-- | Pack up to eight bools in a byte.
boolsToWord8 :: [Bool] -> Word8
boolsToWord8 [] = 0
boolsToWord8 xs = foldl setBit 0 (map snd $ filter fst $ zip xs [0 .. 7])

-- | Get matching transactions from Merkle block. The partial tree must
-- rebuild the Merkle root of the header that came in the same message. That
-- is all this checks: the caller has to validate the header itself, its proof
