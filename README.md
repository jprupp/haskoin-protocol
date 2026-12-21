# haskoin-protocol

The peer-to-peer protocols of Bitcoin Core 32.1 and Bitcoin Cash Node 29.2.0
as pure state machines, for simulating peers in tests.

## What it is

The peer-to-peer protocol of Bitcoin and Bitcoin Cash is defined by what the
reference nodes do, not by a specification. This package translates the
rules of each node for one connection into a pure function: feed it what
the peer sent, or the passing of time, and it returns what the node would
do, each step with the upstream file and line that decides it. The rules
are also written out in prose in [doc/protocol](doc/protocol/README.md).

## What it is for

Tests. A program that talks to a node, such as a peer of the network or a
client of its messages, can be run against a machine instead of a real
node: the test is fast, needs no process, and sees exactly what the node
does and why. A machine is also an oracle: compare what a program did with
what the machine says a node would have done.

```haskell
import Haskoin.Network.Constants (btc)
import Haskoin.Protocol

-- The node is Bitcoin Core on mainnet; the peer connected to it.
let conn0 = start (machine btc) setup
    (conn1, effects) = step env conn0 (Receive (MVersion ourVersion))
```

## Where it came from

The machines were written in haskoin-core (commit `98d52b15`) and removed
from it in `d9b28c4f`: a full peer-to-peer implementation does not belong in
core. This package keeps the machines, their specs and the report, ported to
haskoin-core 5, with the message types they read.

It is a frozen reference: it follows Bitcoin Core 32.1 and Bitcoin Cash Node
29.2.0 and is not brought forward to newer releases. It is not on Hackage.
Its dependency on haskoin-core is a git commit (`stack.yaml`, `flake.nix`).

## Development

`haskell-dev test` and `haskell-dev docs`, from
[jprupp/tools](https://github.com/jprupp/tools), in `nix develop`.
