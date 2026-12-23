# Getting Started

## Prerequisites

- [Nix](https://nixos.org/download.html) with flakes enabled
- Or: GHC 9.12.2, cabal-install, and the Cardano Haskell package
  repository ([CHaP](https://github.com/IntersectMBO/cardano-haskell-packages))

## Building with Nix (recommended)

```bash
# Clone the repository
git clone https://github.com/cardano-foundation/cardano-balance-transaction.git
cd cardano-balance-transaction

# Enter the development shell
nix develop

# Build the library and tests through the same flake path used by CI
just build

# Run the test suite
just unit
```

`just build` runs `nix build .#lib .#unit-tests` and `just unit` runs
`nix run .#unit-tests`; both match the CI workflow. Inside `nix develop`
you can also drive cabal directly:

```bash
cabal build lib:cardano-balance-tx -O0
cabal test unit -O0
```

## Building without Nix

You need GHC 9.12.2 and access to CHaP. Add to your
`cabal.project` (or use the one in this repository):

```
repository cardano-haskell-packages
  url: https://chap.intersectmbo.org/
  secure: True
```

Then:

```bash
cabal update
cabal build lib:cardano-balance-tx -O0
cabal test unit -O0
```

## Test suite

The test suite combines QuickCheck property tests with golden tests
ported from `cardano-wallet` (including serialization round-trips across
the Babbage, Conway, and Dijkstra golden fixtures under `test/data/`).
Run it with:

```bash
just unit
```

Filter to a subset by passing a match pattern:

```bash
just unit "Surplus"
```

Or, inside `nix develop`, with verbose cabal output:

```bash
cabal test unit -O0 --test-show-details=direct
```

## End-to-end tests

The `e2e` suite checks that a node accepts what `balanceTx` produces. It
starts a private network of one `cardano-node` 11.2.4 with keys and
genesis files made for the run, balances Conway transactions with the
node's protocol parameters and UTxO, signs and submits them, and reads
their outputs back from the ledger. It covers a plain payment, tokens in
the change, needed Plutus and native scripts in the reference script of a
spent input and of a reference input, minting with a Plutus script from
the witness set, and a transaction altered after balancing, which the
node must reject.

```bash
just e2e    # nix run .#e2e-tests
```

The node has no peers and listens on 127.0.0.1 only. The node and its
temporary directory are removed when the run ends, also when a case fails
or the run is interrupted (not when it is killed with `SIGKILL`). The end
of the node's log is printed on failure.

`cardano-node` and `cardano-cli` are programs from the `release-node`
flake input; no Haskell package of theirs is a dependency. Only the
end-to-end tests build them, from the IOG binary cache
(`https://cache.iog.io`); without that cache Nix compiles them from
source. `cabal test e2e` alone does not work: the suite takes the paths
of the two programs as arguments.

## Documentation site

Build or serve the MkDocs documentation locally:

```bash
just docs-serve   # serve at http://127.0.0.1:8000
just docs-build   # mkdocs build --strict
```

`just docs-serve` runs `mkdocs serve` and `just docs-build` runs
`mkdocs build --strict`. The MkDocs toolchain is provided by the
`github:paolino/dev-assets?dir=mkdocs` flake (see the `docs` job in
`.github/workflows/ci.yml`).
