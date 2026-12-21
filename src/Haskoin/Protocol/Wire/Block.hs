{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Haskoin.Protocol.Wire.Block
-- Copyright   : No rights reserved
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The messages that ask for blocks and headers by a locator (@getblocks@,
-- @getheaders@), the @headers@ answer, and the work of a header, which a
-- node adds up to compare chains.
module Haskoin.Protocol.Wire.Block
  ( BlockLocator,
    GetBlocks (..),
    GetHeaders (..),
    BlockHeaderCount,
    Headers (..),
    headerWork,
  )
where

import Control.DeepSeq
import Control.Monad (liftM2)
import Data.Bits (shiftL)
import Data.Persist
import Data.Word (Word32)
import GHC.Generics (Generic)
import Haskoin.Block.Common
import Haskoin.Network.Common
import Haskoin.Protocol.Wire.Common (getVarIntListMax, maxHeadersSize, maxLocatorSize)

-- | A block locator is a set of block headers, denser towards the best block
-- and sparser towards the genesis block. It starts at the highest block known.
-- It is used by a node to synchronize against the network. When the locator is
-- provided to a peer, it will send back block hashes starting from the first
-- block in the locator that it recognizes.
type BlockLocator = [BlockHash]

-- | Data type representing a getblocks message request. It is used in the
-- bitcoin protocol to retrieve blocks from a peer by providing it a
-- 'BlockLocator' object. The response to a t'GetBlocks' message is an @Inv@
-- message containing a list of block hashes that the peer believes this node is
-- missing. The number of block hashes in that inv message will end at the stop
-- block hash, at at the tip of the chain, or after 500 entries, whichever comes
-- earlier.
data GetBlocks = GetBlocks
  { version :: !Word32,
    -- | block locator object
    locator :: !BlockLocator,
    -- | hash of the last desired block
    stop :: !BlockHash
  }
  deriving (Eq, Show, Read, Generic, NFData)

-- | A locator of more than 'maxLocatorSize' hashes fails the parse. Bitcoin
-- Core and Bitcoin Cash Node disconnect a peer that sends one.
instance Persist GetBlocks where
  get =
    GetBlocks
      <$> getLE @Word32
      <*> getVarIntListMax "getblocks" maxLocatorSize get
      <*> get
  put (GetBlocks v xs h) = do
    putLE @Word32 v
    putVarIntList put xs
    put h

-- | Similar to the t'GetBlocks' message type but for retrieving block headers
-- only. The response to a t'GetHeaders' request is a t'Headers' message
-- containing a list of block headers. A maximum of 2000 block headers can be
-- returned. t'GetHeaders' is used by simplified payment verification (SPV)
-- clients to exclude block contents when synchronizing the block chain.
data GetHeaders = GetHeaders
  { version :: !Word32,
    -- | block locator object
    locator :: !BlockLocator,
    -- | hash of the last desired block header
    stop :: !BlockHash
  }
  deriving (Eq, Show, Read, Generic, NFData)

-- | A locator of more than 'maxLocatorSize' hashes fails the parse. Bitcoin
-- Core and Bitcoin Cash Node disconnect a peer that sends one.
instance Persist GetHeaders where
  get =
    GetHeaders
      <$> getLE @Word32
      <*> getVarIntListMax "getheaders" maxLocatorSize get
      <*> get
  put (GetHeaders v xs h) = do
    putLE @Word32 v
    putVarIntList put xs
    put h

-- | t'BlockHeader' type with a transaction count as t'VarInt'
type BlockHeaderCount = (BlockHeader, VarInt)

-- | The t'Headers' type is used to return a list of block headers in
-- response to a t'GetHeaders' message.
newtype Headers = Headers
  { -- | list of block headers with transaction count
    list :: [BlockHeaderCount]
  }
  deriving (Eq, Show, Read, Generic, NFData)

-- | A message of more than 'maxHeadersSize' headers fails the parse, as soon
-- as the count is read. Bitcoin Core and Bitcoin Cash Node check the count
-- before they read the headers, and punish a peer that sends more.
instance Persist Headers where
  get =
    Headers <$> getVarIntListMax "headers" maxHeadersSize (liftM2 (,) get get)
  put (Headers xs) =
    putVarIntList (\(a, b) -> put a >> put b) xs

-- | Decode the compact number used in the difficulty target of a block.

-- | Returns the work represented by this block. Work is defined as the number
-- of tries needed to solve a block in the average case with respect to the
-- target. A header whose bits are negative, overflow or are zero has no work,
-- like @GetBlockProof@ in Bitcoin Core.
headerWork :: BlockHeader -> Integer
headerWork bh
  | target <= 0 || over = 0
  | otherwise = largestHash `div` (target + 1)
  where
    (target, over) = decodeCompact bh.bits
    largestHash = 1 `shiftL` 256
