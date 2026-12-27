# Instructions for Claude

## What this package is

A frozen reference: the peer-to-peer protocols of Bitcoin Core 32.1 and
Bitcoin Cash Node 29.2.0 as pure state machines, with the report in
`doc/protocol/`, for simulating peers in tests. It is never released on
Hackage. Do not bring it to a newer upstream release, a newer haskoin-core
or a newer snapshot unless Jean-Pierre asks for it. Read
`claude-notes/protocol.md` before you change a machine.

## Rules of the code

- Every effect of a machine carries a `Cite` of the upstream file and line
  that decides it. A change to a rule changes its `Cite` and the report with
  it; `scripts/protocol-cites.sh core|bchn CHECKOUT` checks them.
- Plain types and plain functions: no monad transformer library, no
  Liquid Haskell. The handlers' monads are written out in
  `BitcoinCore/Machine.hs` and `BitcoinCashNode/State.hs`.
- Format with ormolu (`haskell-format`); ormolu wins. Every line is under
  120 columns.

## Tests

- `haskell-dev test` runs the specs; `haskell-dev docs` builds and checks the
  Haddock. Both must pass before a change is done.
- A test passes or fails on events: the effects a machine returns, a
  value, a message. Avoid sleeping then looking, and bounds on elapsed time.
  A timeout is a backstop against a hang, and its expiry is a failure.
  Polling, when needed, backs off in tens to hundreds of milliseconds and
  lives in a module named `*Backoff.hs`. `threadDelay` has legitimate uses;
  avoid it, don't forbid it. `haskell-dev test` warns of a sleep or
  clock read that a change adds to the tests.

## Documentation

A change updates, in the same commit, the Haddock it affects, the report in
`doc/protocol/`, `README.md` and `CHANGELOG.md`. Write for a human reader:
what a thing is for first, then how to use it; plain words.
