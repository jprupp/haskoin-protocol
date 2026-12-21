{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- |
-- Module      : Haskoin.Protocol.BitcoinCore.Machine
-- Copyright   : No rights reserved
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- The small state monad in which the handlers of
-- "Haskoin.Protocol.BitcoinCore" are written, and the primitives
-- that every handler uses: send a message, drop one, disconnect, flag
-- misbehaviour, draw randomness.
--
-- The handlers are translations of C++ functions that mutate the state of
-- a peer and push messages as they go, and stop early with @return@. A
-- state monad that collects t'Effect's in order keeps the translation close
-- to that shape, so that a reader can follow both side by side. The
-- alternative, threading a state and a list of effects through every
-- function by hand, made the handlers twice as long and hid the order of the
-- decisions, which is what the machine is for.
--
-- A handler stops early with 'stop', as the C++ function returns; 'scoped'
-- runs a sub-handler whose early return ends only that sub-handler.
--
-- 'send' applies the one filter of the transport that a peer can observe:
-- on a private broadcast connection, the node sends only @version@,
-- @verack@, @inv@, @tx@ and @ping@ (@CConnman::PushMessage@,
-- @src\/net.cpp@).
module Haskoin.Protocol.BitcoinCore.Machine
  ( M,
    Run (..),
    runM,
    stop,
    scoped,
    opts,
    env,
    now,
    getS,
    putS,
    modifyS,
    modifyBlocks,
    modifyTxRelay,
    emit,
    send,
    ignore,
    process,
    disconnect,
    misbehaving,
    random,
    isConn,
    isInbound,
    isPrivateBroadcast,
    whenM,
    unlessM,
  )
where

import Control.Monad (unless, when)
import Data.Text (Text)
import Haskoin.Network.Constants (KnownNetwork)
import Haskoin.Protocol.BitcoinCore.State
import Haskoin.Protocol.Types
import Haskoin.Protocol.Wire.Message (Message (..))

-- | What a step works on: the options and the environment, which do not
-- change, the state of the peer, and the effects so far, newest first.
data Run n = Run
  { options :: !(Options n),
    environment :: Env n,
    state :: !(State n),
    effects :: ![Effect n]
  }

-- | The monad of the handlers: a state, and an early exit. It is a plain
-- function of the t'Run', written out here so that the package needs no
-- library of monads.
newtype M n a = M (Run n -> Result n a)

-- | Where a handler got to: a value, or a 'stop', with the run so far.
data Result n a
  = Going !(Run n) a
  | Stopped !(Run n)

instance Functor (M n) where
  fmap f (M m) = M $ \r -> case m r of
    Going r' a -> Going r' (f a)
    Stopped r' -> Stopped r'

instance Applicative (M n) where
  pure a = M $ \r -> Going r a
  mf <*> ma = mf >>= \f -> f <$> ma

instance Monad (M n) where
  M m >>= k = M $ \r -> case m r of
    Going r' a -> let M m' = k a in m' r'
    Stopped r' -> Stopped r'

-- | Run a handler: the new state and the effects in the order they
-- happened.
runM :: (KnownNetwork n) => Options n -> Env n -> State n -> M n () -> (State n, [Effect n])
runM o e s m =
  let M m' = scoped m
   in case m' (Run o e s []) of
        Going r () -> (r.state, reverse r.effects)
        Stopped r -> (r.state, reverse r.effects)

-- | Return from the handler now, keeping what it did so far.
stop :: (KnownNetwork n) => M n a
stop = M Stopped

-- | Run a sub-handler; its 'stop' returns to here.
scoped :: (KnownNetwork n) => M n () -> M n ()
scoped (M m) = M $ \r -> case m r of
  Going r' () -> Going r' ()
  Stopped r' -> Going r' ()

-- | A part of the run.
gets :: (KnownNetwork n) => (Run n -> a) -> M n a
gets f = M $ \r -> Going r (f r)

-- | Change the run.
modify' :: (KnownNetwork n) => (Run n -> Run n) -> M n ()
modify' f = M $ \r -> let !r' = f r in Going r' ()

-- | The options of the node.
opts :: (KnownNetwork n) => M n (Options n)
opts = gets (.options)

-- | The environment of this step.
env :: (KnownNetwork n) => M n (Env n)
env = gets (.environment)

-- | The time of this step.
now :: (KnownNetwork n) => M n Micros
now = gets (.environment.now)

-- | The state of the peer.
getS :: (KnownNetwork n) => M n (State n)
getS = gets (.state)

-- | Replace the state of the peer.
putS :: (KnownNetwork n) => State n -> M n ()
putS s = modify' $ \r -> r {state = s}

-- | Change the state of the peer.
modifyS :: (KnownNetwork n) => (State n -> State n) -> M n ()
modifyS f = modify' $ \r -> r {state = f r.state}

-- | Change the block download state.
modifyBlocks :: (KnownNetwork n) => (BlockState n -> BlockState n) -> M n ()
modifyBlocks f = modifyS $ \s -> s {blocks = f s.blocks}

-- | Change the transaction relay state, if there is one.
modifyTxRelay :: (KnownNetwork n) => (TxRelay -> TxRelay) -> M n ()
modifyTxRelay f = modifyS $ \s -> s {txRelay = f <$> s.txRelay}

-- | Record an effect.
emit :: (KnownNetwork n) => Action n -> Cite -> M n ()
emit a c = modify' $ \r -> r {effects = Effect a c : r.effects}

-- | Send a message, and note the time of the last send for the inactivity
-- checks. On a private broadcast connection, only the messages that
-- @CConnman::PushMessage@ lets through are sent; the others are dropped
-- without a trace, as upstream does.
send :: (KnownNetwork n) => Message n -> Cite -> M n ()
send m c = do
  pb <- isPrivateBroadcast
  unless (pb && not (allowed m)) $ do
    t <- now
    modifyS $ \s -> s {lastSend = Just t}
    emit (Send m) c
  where
    allowed (MVersion _) = True
    allowed MVerAck = True
    allowed (MInv _) = True
    allowed (MTx _) = True
    allowed (MPing _) = True
    allowed _ = False

-- | Drop the message without an answer.
ignore :: (KnownNetwork n) => Cite -> M n ()
ignore = emit Ignore

-- | An effect on the rest of the node that the peer does not see.
process :: (KnownNetwork n) => Text -> Cite -> M n ()
process t = emit (Process t)

-- | Close the connection (@fDisconnect = true@). Nothing more is processed
-- for the peer after this.
disconnect :: (KnownNetwork n) => DisconnectReason -> Cite -> M n ()
disconnect r c = do
  modifyS $ \s -> s {disconnected = True}
  emit (Disconnect r) c

-- | @Misbehaving@: flag the peer for discouragement, which
-- @MaybeDiscourageAndDisconnect@ acts on before the node sends anything
-- more. There is no score in Bitcoin Core 32.1: one call is enough. The
-- t'Cite' is kept to explain the 'Discourage' effect when it comes.
misbehaving :: (KnownNetwork n) => Cite -> M n ()
misbehaving c = modifyS $ \s -> s {shouldDiscourage = Just c}

-- | Draw from the randomness of the node.
random :: (KnownNetwork n) => (Rng -> (a, Rng)) -> M n a
random f = do
  s <- getS
  let (a, g) = f s.rng
  putS s {rng = g}
  return a

-- | The connection is of this type.
isConn :: (KnownNetwork n) => ConnectionType -> M n Bool
isConn t = (== t) . (.connectionType) <$> getS

-- | The peer connected to the node.
isInbound :: (KnownNetwork n) => M n Bool
isInbound = isConn Inbound

-- | A private broadcast connection.
isPrivateBroadcast :: (KnownNetwork n) => M n Bool
isPrivateBroadcast = isConn PrivateBroadcast

-- | Run an action if a condition holds.
whenM :: (KnownNetwork n) => M n Bool -> M n () -> M n ()
whenM c a = c >>= \b -> when b a

-- | Run an action unless a condition holds.
unlessM :: (KnownNetwork n) => M n Bool -> M n () -> M n ()
unlessM c a = c >>= \b -> unless b a
