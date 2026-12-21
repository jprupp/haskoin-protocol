{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Haskoin.Protocol.Wire.Message
-- Copyright   : No rights reserved
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Peer-to-peer network message serialization.
module Haskoin.Protocol.Wire.Message
  ( -- * Network Message
    Message (..),
    MessageHeader (..),
    msgType,
    putMessage,
    getMessage,
    maxPayloadSize,
  )
where

import Control.DeepSeq
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Persist
import Data.Word (Word32)
import GHC.Generics (Generic)
import Haskoin.Block.Common
import Haskoin.Crypto.Hash
import Haskoin.Network.Data
import Haskoin.Protocol.Params (maxMessageSize, maxProtocolMessageSize)
import Haskoin.Protocol.Wire.Block
import Haskoin.Protocol.Wire.BlockFilter
import Haskoin.Protocol.Wire.Bloom
import Haskoin.Protocol.Wire.Common
import Haskoin.Protocol.Wire.CompactBlock
import Haskoin.Protocol.Wire.Merkle
import Haskoin.Transaction.Common
import Haskoin.Util.Helpers (lookAhead)

-- | Data type representing the header of a 'Message'. All messages sent between
-- nodes contain a message header.
data MessageHeader = MessageHeader
  { -- | magic bytes identify network
    magic :: !Word32,
    -- | message type
    cmd :: !MessageCommand,
    -- | length of payload
    size :: !Word32,
    -- | checksum of payload
    checksum :: !CheckSum32
  }
  deriving (Eq, Show, Generic, NFData)

instance Persist MessageHeader where
  get =
    MessageHeader
      <$> getBE @Word32
      <*> get
      <*> getLE @Word32
      <*> get

  put (MessageHeader m c l chk) = do
    putBE @Word32 m
    put c
    putLE @Word32 l
    put chk

-- | The 'Message' type is used to identify all the valid messages that can be
-- sent between bitcoin peers. Only values of type 'Message' will be accepted
-- by other bitcoin peers as bitcoin protocol messages need to be correctly
-- serialized with message headers. Serializing a 'Message' value will
-- include the t'MessageHeader' with the correct checksum value automatically.
-- No need to add the t'MessageHeader' separately.
data Message n
  = MVersion !Version
  | MVerAck
  | MAddr !Addr
  | MAddrV2 !AddrV2
  | MSendAddrV2
  | MInv !Inv
  | MGetData !GetData
  | MNotFound !NotFound
  | MGetBlocks !GetBlocks
  | MGetHeaders !GetHeaders
  | MTx !(Tx n)
  | MBlock !(Block n)
  | MMerkleBlock !MerkleBlock
  | MHeaders !Headers
  | MGetAddr
  | MFilterLoad !FilterLoad
  | MFilterAdd !FilterAdd
  | MFilterClear
  | MPing !Ping
  | MPong !Pong
  | MAlert !Alert
  | MMempool
  | MReject !Reject
  | MSendHeaders
  | MFeeFilter !FeeFilter
  | MSendCompact !SendCompact
  | MCompactBlock !(CompactBlock n)
  | MGetBlockTxn !GetBlockTxn
  | MBlockTxn !(BlockTxn n)
  | MGetCFilters !GetCFilters
  | MCFilter !CFilter
  | MGetCFHeaders !GetCFHeaders
  | MCFHeaders !CFHeaders
  | MGetCFCheckpt !GetCFCheckpt
  | MCFCheckpt !CFCheckpt
  | MWtxidRelay
  | MSendTxRcncl !SendTxRcncl
  | -- | a message of a command this library does not know, with its payload
    MOther !ByteString !ByteString
  deriving (Eq, Show, Generic, NFData)

-- | Get 'MessageCommand' assocated with a message.
msgType :: Message n -> MessageCommand
msgType (MVersion _) = MCVersion
msgType MVerAck = MCVerAck
msgType (MAddr _) = MCAddr
msgType (MAddrV2 _) = MCAddrV2
msgType MSendAddrV2 = MCSendAddrV2
msgType (MInv _) = MCInv
msgType (MGetData _) = MCGetData
msgType (MNotFound _) = MCNotFound
msgType (MGetBlocks _) = MCGetBlocks
msgType (MGetHeaders _) = MCGetHeaders
msgType (MTx _) = MCTx
msgType (MBlock _) = MCBlock
msgType (MMerkleBlock _) = MCMerkleBlock
msgType (MHeaders _) = MCHeaders
msgType MGetAddr = MCGetAddr
msgType (MFilterLoad _) = MCFilterLoad
msgType (MFilterAdd _) = MCFilterAdd
msgType MFilterClear = MCFilterClear
msgType (MPing _) = MCPing
msgType (MPong _) = MCPong
msgType (MAlert _) = MCAlert
msgType MMempool = MCMempool
msgType (MReject _) = MCReject
msgType MSendHeaders = MCSendHeaders
msgType (MFeeFilter _) = MCFeeFilter
msgType (MSendCompact _) = MCSendCmpct
msgType (MCompactBlock _) = MCCmpctBlock
msgType (MGetBlockTxn _) = MCGetBlockTxn
msgType (MBlockTxn _) = MCBlockTxn
msgType (MGetCFilters _) = MCGetCFilters
msgType (MCFilter _) = MCCFilter
msgType (MGetCFHeaders _) = MCGetCFHeaders
msgType (MCFHeaders _) = MCCFHeaders
msgType (MGetCFCheckpt _) = MCGetCFCheckpt
msgType (MCFCheckpt _) = MCCFCheckpt
msgType MWtxidRelay = MCWtxidRelay
msgType (MSendTxRcncl _) = MCSendTxRcncl
msgType (MOther c _) = MCOther c

-- | Largest payload that a message of this command may have on a network.
-- On Bitcoin every message is limited to 4,000,000 bytes, as in Bitcoin Core.
-- On Bitcoin Cash a message is limited to 2 MiB, unless it carries block
-- content: @block@, @cmpctblock@ and @blocktxn@ may be twice the block size.
-- This is @CMessageHeader::IsOversized@ in Bitcoin Cash Node. A node should
-- check the length of a message header against this limit before it buffers
-- the payload.
maxPayloadSize :: Network n -> MessageCommand -> Word32
maxPayloadSize net cmd
  | carriesBlock = maxMessageSize net
  | otherwise = min (maxMessageSize net) (maxProtocolMessageSize net)
  where
    carriesBlock = cmd `elem` [MCBlock, MCCmpctBlock, MCBlockTxn]

-- | Read one message of a network. The checks come in this order: the magic
-- bytes, the command name, the length against 'maxPayloadSize' of the
-- command, then the payload is read and its checksum compared. The payload
-- parser sees the declared bytes only. Any failure fails the parse. Bitcoin
-- Core drops a message with a wrong checksum or an invalid command name and
-- keeps the connection, which a caller can do by reading the header itself.
--
-- Transactions, in @tx@, @block@, @cmpctblock@ and @blocktxn@ messages, are
-- read with @getNetworkTx@, and compact block positions are limited as the
-- network requires, see 'getCompactBlock' and 'getGetBlockTxn'.
getMessage :: (KnownChain n) => Network n -> Get (Message n)
getMessage net = do
  -- The magic is checked before the rest of the header is looked at.
  mgc <- lookAhead (getBE @Word32)
  unless
    (mgc == net.magic)
    (fail $ "get: Invalid network magic bytes: " ++ show mgc)
  (MessageHeader _ cmd len chk) <- get
  let limit = maxPayloadSize net cmd
  when (len > limit) $
    fail $
      "get: Message of "
        ++ show len
        ++ " bytes is larger than the limit of "
        ++ show limit
  payload <- getByteString (fromIntegral len)
  unless
    (checkSum32 payload == chk)
    (fail $ "get: Invalid message checksum: " ++ show chk)
  either fail return (runGet (getPayload net cmd len) payload)

getPayload :: (KnownChain n) => Network n -> MessageCommand -> Word32 -> Get (Message n)
getPayload net cmd len =
  case cmd of
    MCVersion -> MVersion <$> get
    MCVerAck -> return MVerAck
    MCAddr -> MAddr <$> get
    MCAddrV2 -> MAddrV2 <$> get
    MCSendAddrV2 -> return MSendAddrV2
    MCInv -> MInv <$> get
    MCGetData -> MGetData <$> get
    MCNotFound -> MNotFound <$> get
    MCGetBlocks -> MGetBlocks <$> get
    MCGetHeaders -> MGetHeaders <$> get
    MCTx -> MTx <$> get
    MCBlock -> MBlock <$> get
    MCMerkleBlock -> MMerkleBlock <$> get
    MCHeaders -> MHeaders <$> get
    MCGetAddr -> return MGetAddr
    MCFilterLoad -> MFilterLoad <$> get
    MCFilterAdd -> MFilterAdd <$> get
    MCFilterClear -> return MFilterClear
    MCPing -> MPing <$> get
    MCPong -> MPong <$> get
    MCAlert -> MAlert <$> get
    MCMempool -> return MMempool
    MCReject -> MReject <$> get
    MCSendHeaders -> return MSendHeaders
    MCFeeFilter -> MFeeFilter <$> get
    MCSendCmpct -> MSendCompact <$> getSendCompact net
    MCCmpctBlock -> MCompactBlock <$> getCompactBlock net
    MCGetBlockTxn -> MGetBlockTxn <$> getGetBlockTxn net
    MCBlockTxn -> MBlockTxn <$> getBlockTxn net
    MCGetCFilters -> MGetCFilters <$> get
    MCCFilter -> MCFilter <$> get
    MCGetCFHeaders -> MGetCFHeaders <$> get
    MCCFHeaders -> MCFHeaders <$> get
    MCGetCFCheckpt -> MGetCFCheckpt <$> get
    MCCFCheckpt -> MCFCheckpt <$> get
    MCWtxidRelay -> return MWtxidRelay
    MCSendTxRcncl -> MSendTxRcncl <$> get
    MCOther c -> MOther c <$> getByteString (fromIntegral len)

-- | The message as the network carries it: on a network without SegWit,
-- its transactions without their witness. A message whose transactions
-- have no witness list is given back as it is, and not built again: that
-- is every message that was read on such a network, and a block has
-- thousands of transactions.
carried :: Network n -> Message n -> Message n
carried net msg
  | net.segWit = msg
  | otherwise = case msg of
      MTx tx | listed tx -> MTx (bare tx)
      MBlock b | any listed b.txs -> MBlock (Block b.header (map bare b.txs))
      MCompactBlock c
        | any (listed . (.tx)) c.prefilled ->
            let prefilled = [PrefilledTx p.index (bare p.tx) | p <- c.prefilled]
             in MCompactBlock (CompactBlock c.header c.nonce c.shortIds prefilled)
      MBlockTxn t | any listed t.transactions -> MBlockTxn (BlockTxn t.hash (map bare t.transactions))
      _ -> msg
  where
    listed :: Tx n -> Bool
    listed tx = not (null tx.witness)
    bare :: Tx n -> Tx n
    bare tx = Tx tx.version tx.inputs tx.outputs [] tx.locktime

-- | Serializer for network messages.
--
-- Transactions, in @tx@, @block@, @cmpctblock@ and @blocktxn@ messages, are
-- written as @getNetworkTx@ reads them. On a network with SegWit that is
-- the extended format of BIP 144 for a transaction with a witness. On a
-- network without SegWit it is the old format, and a witness is not
-- written: Bitcoin Cash Node has no witness format, and would read the
-- marker of BIP 144 as an input count of zero, and so a transaction that
-- nobody sent. The transaction keeps its id, which leaves the witness out.
putMessage :: (KnownChain n) => Network n -> Message n -> Put ()
putMessage net msg = do
  let (cmd, payload) =
        case carried net msg of
          MVersion m -> (MCVersion, runPut $ put m)
          MVerAck -> (MCVerAck, B.empty)
          MAddr m -> (MCAddr, runPut $ put m)
          MAddrV2 m -> (MCAddrV2, runPut $ put m)
          MSendAddrV2 -> (MCSendAddrV2, B.empty)
          MInv m -> (MCInv, runPut $ put m)
          MGetData m -> (MCGetData, runPut $ put m)
          MNotFound m -> (MCNotFound, runPut $ put m)
          MGetBlocks m -> (MCGetBlocks, runPut $ put m)
          MGetHeaders m -> (MCGetHeaders, runPut $ put m)
          MTx m -> (MCTx, runPut (put m))
          MBlock m -> (MCBlock, runPut (put m))
          MMerkleBlock m -> (MCMerkleBlock, runPut $ put m)
          MHeaders m -> (MCHeaders, runPut $ put m)
          MGetAddr -> (MCGetAddr, B.empty)
          MFilterLoad m -> (MCFilterLoad, runPut $ put m)
          MFilterAdd m -> (MCFilterAdd, runPut $ put m)
          MFilterClear -> (MCFilterClear, B.empty)
          MPing m -> (MCPing, runPut $ put m)
          MPong m -> (MCPong, runPut $ put m)
          MAlert m -> (MCAlert, runPut $ put m)
          MMempool -> (MCMempool, B.empty)
          MReject m -> (MCReject, runPut $ put m)
          MSendHeaders -> (MCSendHeaders, B.empty)
          MFeeFilter m -> (MCFeeFilter, runPut $ put m)
          MSendCompact m -> (MCSendCmpct, runPut $ put m)
          MCompactBlock m -> (MCCmpctBlock, runPut $ put m)
          MGetBlockTxn m -> (MCGetBlockTxn, runPut $ put m)
          MBlockTxn m -> (MCBlockTxn, runPut $ put m)
          MGetCFilters m -> (MCGetCFilters, runPut $ put m)
          MCFilter m -> (MCCFilter, runPut $ put m)
          MGetCFHeaders m -> (MCGetCFHeaders, runPut $ put m)
          MCFHeaders m -> (MCCFHeaders, runPut $ put m)
          MGetCFCheckpt m -> (MCGetCFCheckpt, runPut $ put m)
          MCFCheckpt m -> (MCCFCheckpt, runPut $ put m)
          MWtxidRelay -> (MCWtxidRelay, B.empty)
          MSendTxRcncl m -> (MCSendTxRcncl, runPut $ put m)
          MOther c p -> (MCOther c, p)
      chk = checkSum32 payload
      len = fromIntegral $ B.length payload
      header = MessageHeader net.magic cmd len chk
  put header
  putByteString payload
