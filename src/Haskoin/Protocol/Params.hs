{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- |
-- Module      : Haskoin.Protocol.Params
-- Copyright   : No rights reserved
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The numbers of a chain that the machines read and that haskoin-core no
-- longer keeps in its t'Network': the limits of the messages, the size of a
-- block, the minimum chain work and the spacing of blocks. They are the
-- values of Bitcoin Core 32.1 (@src\/kernel\/chainparams.cpp@) and Bitcoin
-- Cash Node 29.2.0 (@src\/chainparams.cpp@), the releases the machines
-- translate.
--
-- Every network of "Haskoin.Network.Constants" has them. A network of
-- another name is an error: the machines would follow rules that no node
-- has.
module Haskoin.Protocol.Params
  ( maxBlockSize,
    maxMessageSize,
    maxProtocolMessageSize,
    maxCompactBlockIndex,
    minimumChainWork,
    targetSpacing,
  )
where

import Data.Word (Word32)
import Haskoin.Network.Data (Network)

-- | The networks by name: the name of 'Haskoin.Network.Constants', or an
-- error that names the network.
params :: Network n -> Params
params net = case net.name of
  "btc" -> bitcoin 0x0145ec036acc5ba740052af1a0
  "btctest" -> bitcoin 0x17f49f702147f10c0eb6
  "btctest4" -> bitcoin 0x0e346a558455ade8eca9
  "btcreg" -> bitcoin 0
  "bch" -> cash 32000000 64000000 0x030fd678912166474fe93f14
  "bchtest4" -> cash 2000000 4000000 0xbd5a1b5bda45b5da
  -- chipnet is testnet4 with other upgrades early: the same numbers
  "bchchip" -> cash 2000000 4000000 0xbd5a1b5bda45b5da
  "bchtest3" -> cash 32000000 64000000 0x011fdbbe582349040762
  "bchreg" -> cash 32000000 64000000 0
  other -> error ("Haskoin.Protocol.Params: no parameters for the network " ++ show other)
  where
    bitcoin work = Params 1000000 4000000 4000000 0xffff work 600
    cash block message work = Params block message 2097152 0xffffffff work 600

data Params = Params
  { pMaxBlockSize :: !Word32,
    pMaxMessageSize :: !Word32,
    pMaxProtocolMessageSize :: !Word32,
    pMaxCompactBlockIndex :: !Word32,
    pMinimumChainWork :: !Integer,
    pTargetSpacing :: !Word32
  }

-- | The largest block, in bytes, as the networks of haskoin-core 3 had it:
-- one megabyte on Bitcoin, the default block size of the network on Bitcoin
-- Cash (32 MB on main, 2 MB on testnet4 and chipnet), which the options of
-- Bitcoin Cash Node start from.
maxBlockSize :: Network n -> Word32
maxBlockSize = pMaxBlockSize . params

-- | The largest payload of a message that carries a block: @block@,
-- @cmpctblock@ and @blocktxn@. Bitcoin Core refuses any message over
-- 4,000,000 bytes (@MAX_PROTOCOL_MESSAGE_LENGTH@); Bitcoin Cash Node refuses
-- those three over twice the block size. On Bitcoin Cash this is a fixed
-- number, twice a block size of 32 MB (4 MB on testnet4 and chipnet), where
-- the node follows a limit that grows when blocks fill up.
maxMessageSize :: Network n -> Word32
maxMessageSize = pMaxMessageSize . params

-- | The largest payload of any other message (@MAX_PROTOCOL_MESSAGE_LENGTH@):
-- 4,000,000 bytes on Bitcoin, 2 MiB on Bitcoin Cash.
maxProtocolMessageSize :: Network n -> Word32
maxProtocolMessageSize = pMaxProtocolMessageSize . params

-- | The largest index of a transaction in a compact block: 16 bits on
-- Bitcoin, 32 on Bitcoin Cash.
maxCompactBlockIndex :: Network n -> Word32
maxCompactBlockIndex = pMaxCompactBlockIndex . params

-- | @nMinimumChainWork@: a chain with less work than this is not synced.
-- Zero on regtest.
minimumChainWork :: Network n -> Integer
minimumChainWork = pMinimumChainWork . params

-- | @nPowTargetSpacing@, in seconds: ten minutes on every network.
targetSpacing :: Network n -> Word32
targetSpacing = pTargetSpacing . params
