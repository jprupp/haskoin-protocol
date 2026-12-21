{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Haskoin.Protocol.Wire.Bloom
-- Copyright   : No rights reserved
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- What a peer does with a Bloom filter of BIP 37 that haskoin-core does not:
-- the @filterload@ and @filteradd@ messages, and the match of a whole block,
-- which a node runs to answer a peer that asked for a filtered block. The
-- filter itself and the match of one transaction are in
-- "Haskoin.Network.Bloom".
module Haskoin.Protocol.Wire.Bloom
  ( FilterLoad (..),
    FilterAdd (..),
    bloomRelevantBlock,
  )
where

import Control.DeepSeq
import Control.Monad (guard, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Persist (Persist (..), runGet)
import Data.Proxy (Proxy (..))
import Data.Sequence qualified as S
import Data.Word
import GHC.Generics (Generic)
import Haskoin.Network.Bloom
import Haskoin.Network.Common
import Haskoin.Network.Constants (KnownNetwork (..))
import Haskoin.Network.Data (ChainFamily (..), Network)
import Haskoin.Script.CashToken (splitTokenData)
import Haskoin.Script.Common
import Haskoin.Transaction.Common
import Haskoin.Util.Marshal (encodeSerial)

-- | Set a new bloom filter on the peer connection.
newtype FilterLoad = FilterLoad {filter :: BloomFilter}
  deriving (Eq, Show, Read, Generic)
  deriving newtype (NFData)

instance Persist FilterLoad where
  get = FilterLoad <$> get
  put (FilterLoad f) = put f

-- | Add the given data element to the connections current filter without
-- requiring a completely new one to be set.
newtype FilterAdd = FilterAdd {get :: ByteString}
  deriving (Eq, Show, Read, Generic)
  deriving newtype (NFData)

-- | An element longer than 'maxFilterAddSize' fails the parse, as Bitcoin
-- Core refuses such a @filteradd@ message.
instance Persist FilterAdd where
  get = do
    dat <- getVarIntBytes
    when (BS.length dat > maxFilterAddSize) $
      fail ("filteradd element of " ++ show (BS.length dat) ++ " bytes is too long")
    return $ FilterAdd dat

  put (FilterAdd bs) = putVarIntBytes bs

-- message, and send the transactions whose flag is set after it.
--
-- On Bitcoin a transaction comes after the ones it spends, and each
-- transaction is tested once with 'bloomRelevantUpdate', on the filter as
-- the transactions before it left it.
--
-- On Bitcoin Cash the transactions of a block are in the order of their ids,
-- so a transaction may stand before the one it spends. One pass would test
-- its inputs before the output it spends is in the filter, and miss it.
-- Bitcoin Cash Node therefore makes two passes, and so does this function:
-- the hash and the outputs of every transaction first, which update the
-- filter, then the inputs of the transactions that did not match, on the
-- filter as the whole block left it. Two folds of 'bloomRelevantUpdate' are
-- not the same thing: the second would test the outputs again, on a filter
-- that holds the outpoints of later transactions.
--
-- The time grows with the size of the block.
bloomRelevantBlock ::
  forall n.
  (KnownNetwork n) =>
  -- | Bloom filter of the peer
  BloomFilter ->
  -- | transactions of the block, in the order of the block
  [Tx n] ->
  -- | one flag for each transaction, and the filter after the block
  ([Bool], BloomFilter)
bloomRelevantBlock b txs
  | cashRules (Proxy @n) = (zipWith (||) found (map (matchInputs afterOutputs) txs), afterOutputs)
  | otherwise = inOrder whole b txs
  where
    (found, afterOutputs) = inOrder matchOutputs b txs
    whole f tx = maybe (False, f) (\f' -> (True, f')) (bloomRelevantUpdate f tx)

-- | Run a match over transactions in order, each one on the filter as the
-- ones before it left it. The fold is strict, so that a block of many
-- transactions builds no chain of suspended filters.
inOrder ::
  (BloomFilter -> Tx n -> (Bool, BloomFilter)) ->
  BloomFilter ->
  [Tx n] ->
  ([Bool], BloomFilter)
inOrder match b0 txs = (reverse flags, final)
  where
    (flags, final) = foldl' step ([], b0) txs
    step (acc, b) tx =
      let (found, b') = match b tx
       in found `seq` b' `seq` (found : acc, b')

-- | Does the network follow the rules of Bitcoin Cash Node? It does when its
-- @chain@ is 'BitcoinCash'.
cashRules :: forall n proxy. (KnownNetwork n) => proxy n -> Bool
cashRules _ = (network :: Network n).chain == BitcoinCash

-- | The first half of the match, @MatchAndInsertOutputs@ in Bitcoin Cash
-- Node: does the filter contain the hash of the transaction, or a data
-- element of one of its output scripts? The filter comes back with the
-- outpoints that the flags ask for.
matchOutputs :: forall n. (KnownNetwork n) => BloomFilter -> Tx n -> (Bool, BloomFilter)
matchOutputs b tx
  -- a shortcut: a filter of no bytes contains every hash and takes no insert
  | S.null b.array = (True, b)
  | otherwise = (hashFound || outputFound, updated)
  where
    net = Proxy :: Proxy n
    hash = txHash tx
    hashFound = bloomContains b (encodeSerial hash)
    (outputFound, updated) = foldl' step (False, b) (zip [0 ..] tx.outputs)
    step :: (Bool, BloomFilter) -> (Word32, TxOut) -> (Bool, BloomFilter)
    step (f, cur) (i, out)
      | any (bloomContains cur) (scriptPushData script) =
          (True, addOutpoint cur i script)
      | otherwise = (f, cur)
      where
        script = lockingScript net out
    addOutpoint :: BloomFilter -> Word32 -> ByteString -> BloomFilter
    addOutpoint cur i script =
      case b.flags of
        BloomUpdateAll -> bloomInsert cur (outpoint i)
        BloomUpdateP2PubKeyOnly
          | paysToKeys net script -> bloomInsert cur (outpoint i)
        _ -> cur
    outpoint i = encodeSerial OutPoint {hash = hash, index = i}

-- | The second half of the match, @MatchInputs@ in Bitcoin Cash Node: does
-- the filter contain an outpoint that the transaction spends, or a data
-- element of one of its input scripts? The filter does not change.
matchInputs :: BloomFilter -> Tx n -> Bool
matchInputs b tx = any inputMatches tx.inputs
  where
    inputMatches :: TxIn -> Bool
    inputMatches input =
      bloomContains b (encodeSerial input.outpoint)
        || any (bloomContains b) (scriptPushData input.script)

-- | The locking script of an output, which is what the filter is tested
-- against. On Bitcoin it is the script field. On Bitcoin Cash the token
-- prefix is taken off, and a field whose prefix is not well formed is all
-- locking script, as @UnwrapScriptPubKey@ leaves it in Bitcoin Cash Node.
lockingScript :: (KnownNetwork n) => proxy n -> TxOut -> ByteString
lockingScript net out
  | cashRules net = either (const out.script) snd (splitTokenData out.script)
  | otherwise = out.script

-- | Is the script pay-to-pubkey or bare multisig, as @Solver@ classifies them
-- in the node of the network (@MatchPayToPubkey@ and @MatchMultisig@)? Keys
-- are tested by size and first byte only.
--
-- The two nodes have the same pay-to-pubkey and not the same multisig.
-- Bitcoin Core takes up to 20 keys (@MAX_PUBKEYS_PER_MULTISIG@), with a
-- number above 16 written as a push of one byte, and a key pushed in any
-- way. Bitcoin Cash Node takes the numbers 'OP_1' to 'OP_16' only, and a key
-- as a direct push only.
paysToKeys :: (KnownNetwork n) => proxy n -> ByteString -> Bool
paysToKeys net script = payToPubkey || multisig
  where
    opCheckSig = 0xac
    payToPubkey =
      or
        [ BS.length script == size + 2
            && BS.take 1 script == BS.singleton (fromIntegral size)
            && BS.takeEnd 1 script == BS.singleton opCheckSig
            && validKeySize (BS.take size (BS.drop 1 script))
        | size <- [65, 33]
        ]
    multisig =
      case runGet get script :: Either String Script of
        Right (Script (m : rest)) ->
          case span isKey rest of
            (keys, [n, OP_CHECKMULTISIG]) -> fromMaybe False $ do
              required <- keyCount m
              total <- keyCount n
              return (required <= total && total == length keys)
            _ -> False
        _ -> False
    cash = cashRules net
    maxKeys = if cash then 16 else 20
    -- 'scriptNumber' gives no number below 1
    keyCount op = do
      count <- scriptNumber op
      guard (count <= maxKeys)
      return count
    isKey (OP_PUSHDATA bs kind) = validKeySize bs && (not cash || kind == OPCODE)
    isKey _ = False

-- | @CPubKey::ValidSize@ of Bitcoin Core: 33 bytes after 02 or 03, 65 bytes
-- after 04, 06 or 07.
validKeySize :: ByteString -> Bool
validKeySize key =
  case BS.uncons key of
    Just (prefix, _)
      | prefix == 2 || prefix == 3 -> BS.length key == 33
      | prefix == 4 || prefix == 6 || prefix == 7 -> BS.length key == 65
    _ -> False

-- | The number that a script operation stands for in a multisig template,
-- as @GetScriptNumber@ reads it in Bitcoin Core: 'OP_1' to 'OP_16', or a
-- minimal push of one byte for 17 and above. It is never below 1.
scriptNumber :: ScriptOp -> Maybe Int
scriptNumber op =
  case op of
    OP_PUSHDATA bs OPCODE
      | [b] <- BS.unpack bs, b > 16 && b < 0x80 -> Just (fromIntegral b)
    OP_PUSHDATA {} -> Nothing
    OP_0 -> Nothing
    OP_1NEGATE -> Nothing
    _ -> do
      bs <- pushOpData op
      case BS.unpack bs of
        [b] -> return (fromIntegral b)
        _ -> Nothing
