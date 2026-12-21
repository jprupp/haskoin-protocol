{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Haskoin.Protocol.Wire.BlockFilter
-- Copyright   : No rights reserved
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Messages of client-side block filtering (BIP 157): @getcfilters@,
-- @cfilter@, @getcfheaders@, @cfheaders@, @getcfcheckpt@ and @cfcheckpt@.
-- The filters themselves are defined by BIP 158.
module Haskoin.Protocol.Wire.BlockFilter
  ( FilterType,
    basicFilterType,
    GetCFilters (..),
    CFilter (..),
    GetCFHeaders (..),
    CFHeaders (..),
    GetCFCheckpt (..),
    CFCheckpt (..),
  )
where

import Control.DeepSeq
import Data.ByteString (ByteString)
import Data.Persist
import Data.Word (Word32, Word8)
import GHC.Generics (Generic)
import Haskoin.Block.Common (BlockHash)
import Haskoin.Crypto.Hash (Hash256)
import Haskoin.Protocol.Wire.Common

-- | Kind of filter, as defined by BIP 158.
type FilterType = Word8

-- | The basic filter type of BIP 158, the only one defined so far.
basicFilterType :: FilterType
basicFilterType = 0

-- | The @getcfilters@ message. It asks for the filters of a range of blocks.
-- BIP 157 limits a range to 1000 blocks.
data GetCFilters = GetCFilters
  { -- | kind of filter
    filterType :: !FilterType,
    -- | height of the first block of the range
    startHeight :: !Word32,
    -- | hash of the last block of the range
    stopHash :: !BlockHash
  }
  deriving (Eq, Show, Generic, NFData)

instance Persist GetCFilters where
  get = GetCFilters <$> get @Word8 <*> getLE @Word32 <*> get
  put g = do
    put @Word8 g.filterType
    putLE @Word32 g.startHeight
    put g.stopHash

-- | The @cfilter@ message: the filter of one block.
data CFilter = CFilter
  { -- | kind of filter
    filterType :: !FilterType,
    -- | hash of the block the filter is for
    blockHash :: !BlockHash,
    -- | the serialized filter
    filterBytes :: !ByteString
  }
  deriving (Eq, Show, Generic, NFData)

instance Persist CFilter where
  get = CFilter <$> get @Word8 <*> get <*> getVarIntBytes
  put c = do
    put @Word8 c.filterType
    put c.blockHash
    putVarIntBytes c.filterBytes

-- | The @getcfheaders@ message. It asks for the filter hashes of a range of
-- blocks, with the filter header before the range. BIP 157 limits a range to
-- 2000 blocks.
data GetCFHeaders = GetCFHeaders
  { -- | kind of filter
    filterType :: !FilterType,
    -- | height of the first block of the range
    startHeight :: !Word32,
    -- | hash of the last block of the range
    stopHash :: !BlockHash
  }
  deriving (Eq, Show, Generic, NFData)

instance Persist GetCFHeaders where
  get = GetCFHeaders <$> get @Word8 <*> getLE @Word32 <*> get
  put g = do
    put @Word8 g.filterType
    putLE @Word32 g.startHeight
    put g.stopHash

-- | The @cfheaders@ message, the answer to t'GetCFHeaders'. The filter header
-- of each block is the double SHA-256 of its filter hash and the previous
-- filter header.
data CFHeaders = CFHeaders
  { -- | kind of filter
    filterType :: !FilterType,
    -- | hash of the last block of the range
    stopHash :: !BlockHash,
    -- | filter header of the block before the range
    previousHeader :: !Hash256,
    -- | filter hash of every block of the range
    filterHashes :: ![Hash256]
  }
  deriving (Eq, Show, Generic, NFData)

-- | A message of more than 'maxFilterHashes' filter hashes fails the parse,
-- as BIP 157 requires.
instance Persist CFHeaders where
  get =
    CFHeaders
      <$> get @Word8
      <*> get
      <*> get
      <*> getVarIntListMax "cfheaders" maxFilterHashes get
  put c = do
    put @Word8 c.filterType
    put c.stopHash
    put c.previousHeader
    putVarIntList put c.filterHashes

-- | The @getcfcheckpt@ message. It asks for the filter headers at every
-- thousandth block up to the given one.
data GetCFCheckpt = GetCFCheckpt
  { -- | kind of filter
    filterType :: !FilterType,
    -- | hash of the last block of the chain to cover
    stopHash :: !BlockHash
  }
  deriving (Eq, Show, Generic, NFData)

instance Persist GetCFCheckpt where
  get = GetCFCheckpt <$> get @Word8 <*> get
  put g = do
    put @Word8 g.filterType
    put g.stopHash

-- | The @cfcheckpt@ message, the answer to t'GetCFCheckpt'.
data CFCheckpt = CFCheckpt
  { -- | kind of filter
    filterType :: !FilterType,
    -- | hash of the last block of the chain covered
    stopHash :: !BlockHash,
    -- | filter headers at heights 1000, 2000, and so on
    filterHeaders :: ![Hash256]
  }
  deriving (Eq, Show, Generic, NFData)

instance Persist CFCheckpt where
  get = CFCheckpt <$> get @Word8 <*> get <*> getVarIntList get
  put c = do
    put @Word8 c.filterType
    put c.stopHash
    putVarIntList put c.filterHeaders
