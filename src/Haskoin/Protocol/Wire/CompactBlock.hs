{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Haskoin.Protocol.Wire.CompactBlock
-- Copyright   : No rights reserved
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Messages of the compact block relay protocol (BIP 152): @sendcmpct@,
-- @cmpctblock@, @getblocktxn@ and @blocktxn@.
module Haskoin.Protocol.Wire.CompactBlock
  ( SendCompact (..),
    CompactBlock (..),
    PrefilledTx (..),
    GetBlockTxn (..),
    BlockTxn (..),
    maxShortId,
    getSendCompact,
    getCompactBlock,
    getGetBlockTxn,
    getBlockTxn,
  )
where

import Control.DeepSeq
import Control.Monad (when)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.Maybe (isNothing)
import Data.Persist
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Generics (Generic)
import Haskoin.Block.Common (BlockHash, BlockHeader)
import Haskoin.Network.Data (KnownChain, Network)
import Haskoin.Protocol.Params (maxCompactBlockIndex)
import Haskoin.Protocol.Wire.Common
import Haskoin.Transaction.Common (Tx)

-- | The @sendcmpct@ message. It tells the peer whether to announce new blocks
-- as compact blocks, and which version of the protocol to use. Version 1
-- identifies transactions by their txid and version 2 by their wtxid.
--
-- On the wire the announce flag is one byte. This instance has no network,
-- and reads any byte but 0 as 'True', the wider reading of the two nodes.
-- Read a message of a network with 'getSendCompact', as
-- 'Haskoin.Protocol.Wire.Message.getMessage' does.
data SendCompact = SendCompact
  { -- | announce blocks with @cmpctblock@ instead of @inv@ or @headers@
    announce :: !Bool,
    -- | compact block protocol version
    version :: !Word64
  }
  deriving (Eq, Show, Read, Generic, NFData)

instance Persist SendCompact where
  get = SendCompact <$> ((/= 0) <$> get @Word8) <*> getLE @Word64
  put (SendCompact a v) = do
    put @Word8 (if a then 1 else 0)
    putLE @Word64 v

-- | Read a @sendcmpct@ message of a network. On a network without a fork id
-- an announce byte other than 0 and 1 fails the parse. BIP 152 says that the
-- byte "MUST have a value of either 1 or 0", and Bitcoin Core discourages
-- and disconnects the peer that sends another value ("invalid sendcmpct
-- announce field"). On a Bitcoin Cash network any byte but 0 is 'True':
-- Bitcoin Cash Node reads the byte into a @bool@ and keeps the peer.
--
-- Both fields are read before the byte is judged, as in Bitcoin Core, so a
-- message that is cut short fails for its length.
getSendCompact :: Network n -> Get SendCompact
getSendCompact net = do
  byte <- get @Word8
  v <- getLE @Word64
  when (byte > 1 && isNothing net.sigHashForkId) $
    fail ("sendcmpct: the announce byte must be 0 or 1, and it is " ++ show byte)
  return (SendCompact (byte /= 0) v)

-- | Largest short transaction identifier. Short identifiers are six bytes.
maxShortId :: Word64
maxShortId = 0xffffffffffff

getShortId :: Get Word64
getShortId = do
  low <- getLE @Word32
  high <- getLE @Word16
  return $ fromIntegral high `shiftL` 32 .|. fromIntegral low

putShortId :: Word64 -> Put ()
putShortId x
  | x > maxShortId = error ("Short transaction id does not fit six bytes: " ++ show x)
  | otherwise = do
      putLE @Word32 (fromIntegral x)
      putLE @Word16 (fromIntegral (x `shiftR` 32))

-- | A transaction sent along with a compact block, with its position in the
-- block.
data PrefilledTx n = PrefilledTx
  { -- | position of the transaction in the block
    index :: !Word32,
    -- | the transaction
    tx :: !(Tx n)
  }
  deriving (Eq, Show, Generic, NFData)

-- | The @cmpctblock@ message: a block header with short identifiers for most
-- of its transactions, and the full transactions the sender expects the peer
-- to lack. Positions in the block are absolute here; on the wire each one is
-- encoded as its distance from the previous one, as BIP 152 requires.
data CompactBlock n = CompactBlock
  { -- | block header
    header :: !BlockHeader,
    -- | nonce the short identifiers were computed with
    nonce :: !Word64,
    -- | short identifiers of the transactions not sent in full
    shortIds :: ![Word64],
    -- | transactions sent in full, in order of their position
    prefilled :: ![PrefilledTx n]
  }
  deriving (Eq, Show, Generic, NFData)

-- | This form knows no network, so it takes positions of up to 32 bits and
-- reads transactions in the extended format. Use 'getCompactBlock' for a
-- message from a peer.
instance (KnownChain n) => Persist (CompactBlock n) where
  get = compactBlockWith maxBound get

  put c = do
    put c.header
    putLE @Word64 c.nonce
    putVarIntList putShortId c.shortIds
    putDifferentialList (.index) (put . (.tx)) c.prefilled

-- | The @getblocktxn@ message. It asks for the transactions at the given
-- positions of a block. Positions are absolute here and differentially
-- encoded on the wire.
data GetBlockTxn = GetBlockTxn
  { -- | hash of the block
    hash :: !BlockHash,
    -- | positions of the wanted transactions, in increasing order
    indexes :: ![Word32]
  }
  deriving (Eq, Show, Generic, NFData)

-- | This form knows no network, so it takes positions of up to 32 bits. Use
-- 'getGetBlockTxn' for a message from a peer.
instance Persist GetBlockTxn where
  get = GetBlockTxn <$> get <*> getDifferentialList maxBound return
  put g = do
    put g.hash
    putDifferentialList id (const (return ())) g.indexes

-- | The @blocktxn@ message, the answer to t'GetBlockTxn'.
data BlockTxn n = BlockTxn
  { -- | hash of the block
    hash :: !BlockHash,
    -- | the requested transactions, in the order they were asked for
    transactions :: ![Tx n]
  }
  deriving (Eq, Show, Generic, NFData)

instance (KnownChain n) => Persist (BlockTxn n) where
  get = BlockTxn <$> get <*> getVarIntList get
  put b = do
    put b.hash
    putVarIntList put b.transactions

-- | Read a @cmpctblock@ message of a network. On Bitcoin a position above
-- 65535 fails the parse, and so does a block of more than 65535
-- transactions, as in Bitcoin Core ("indexes overflowed 16 bits"). On
-- Bitcoin Cash positions have 32 bits, as in Bitcoin Cash Node, and the
-- transactions are read in the old format.
getCompactBlock :: (KnownChain n) => Network n -> Get (CompactBlock n)
getCompactBlock net = compactBlockWith (maxCompactBlockIndex net) get

compactBlockWith :: Word32 -> Get (Tx n) -> Get (CompactBlock n)
compactBlockWith maxIndex getTx = do
  header <- get
  nonce <- getLE @Word64
  shortIds <- getVarIntList getShortId
  prefilled <- getDifferentialList maxIndex (\i -> PrefilledTx i <$> getTx)
  -- The positions of a block of n transactions are 0 to n - 1, and Bitcoin
  -- Core refuses a count above the largest value of its position type.
  when (toInteger (length shortIds) + toInteger (length prefilled) > toInteger maxIndex) $
    fail ("Compact block: indexes overflowed " ++ show (indexBits maxIndex) ++ " bits")
  return (CompactBlock header nonce shortIds prefilled)

-- | Read a @getblocktxn@ message of a network. On Bitcoin a position above
-- 65535 fails the parse, as in Bitcoin Core ("differential value overflow").
getGetBlockTxn :: Network n -> Get GetBlockTxn
getGetBlockTxn net =
  GetBlockTxn <$> get <*> getDifferentialList (maxCompactBlockIndex net) return

-- | Read a @blocktxn@ message of a network. On a network without SegWit the
-- transactions are read in the old format, see @getNetworkTx@.
getBlockTxn :: (KnownChain n) => Network n -> Get (BlockTxn n)
getBlockTxn _ = BlockTxn <$> get <*> getVarIntList get

-- | Width of the position type that holds this largest position.
indexBits :: Word32 -> Int
indexBits maxIndex
  | maxIndex <= 0xffff = 16
  | otherwise = 32

-- | Read a list whose elements each start with a block position. The first
-- position is written as is, and every later one as its distance from the
-- previous position minus one. A position above the given largest one fails
-- the parse. Positions are strict numbers, so a long list costs no more than
-- its cells.
getDifferentialList :: Word32 -> (Word32 -> Get a) -> Get [a]
getDifferentialList maxIndex element = do
  VarInt count <- get
  when (count > maxListSize) $
    fail ("List count too large: " ++ show count)
  -- Positions increase strictly, so there are at most maxIndex + 1 of them.
  when (count > limit + 1) $ tooFar count
  go count Nothing []
  where
    limit = fromIntegral maxIndex :: Word64
    tooFar x =
      fail ("Block position does not fit " ++ show (indexBits maxIndex) ++ " bits: " ++ show x)
    go 0 _ acc = return (reverse acc)
    go n previous acc = do
      VarInt distance <- get
      -- Checked first, so that the sum below cannot wrap around.
      when (distance > limit) $ tooFar distance
      let position = distance + maybe 0 (\p -> fromIntegral p + 1) previous
      when (position > limit) $ tooFar position
      let !i = fromIntegral position :: Word32
      x <- element i
      go (n - 1) (Just i) (x : acc)

-- | Write a list whose elements each carry a block position, in the encoding
-- that 'getDifferentialList' reads. Positions must be strictly increasing,
-- otherwise their distances cannot be encoded and this is an error.
putDifferentialList :: (a -> Word32) -> (a -> Put ()) -> [a] -> Put ()
putDifferentialList position element xs = do
  putVarInt (length xs)
  go Nothing xs
  where
    go _ [] = return ()
    go previous (x : rest) = do
      let i = position x
      case previous of
        Nothing -> putVarInt i
        Just p
          | i > p -> putVarInt (i - p - 1)
          | otherwise ->
              error ("Block positions must be strictly increasing: " ++ show p ++ " then " ++ show i)
      element x
      go (Just i) rest
