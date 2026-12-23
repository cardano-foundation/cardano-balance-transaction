# Architecture

## Balancing pipeline

Transaction balancing transforms a partial transaction (user-specified
outputs, no inputs or fees) into a fully balanced transaction ready for
signing. The core entry point is `balanceTx` in
`Cardano.Balance.Tx.Balance`.

### Pipeline stages

```mermaid
flowchart TD
    A["Partial Tx + UTxO + Protocol Params"] --> B
    B["1. Coin Selection<br/>(CoinSelection)"]
    B -- "inputs selected" --> C
    C["2. Fee Estimation<br/>(SizeEstimation, Sign)"]
    C -- "fee computed" --> D
    D["3. Change Outputs<br/>(Surplus, TokenBundleSize)"]
    D -- "change distributed" --> E
    E["4. Redeemer Assignment<br/>(Redeemers)"]
    E -- "redeemers reindexed" --> F
    F["5. Validation"]
    F --> G["Balanced Tx (ready to sign)"]
```

### Iteration

The algorithm must iterate because adding inputs changes the
transaction size and therefore the fee. Each iteration:

1. Estimates the fee for the current transaction
2. Runs coin selection if more inputs are needed
3. Recomputes change outputs
4. Checks if the fee has stabilized

Convergence is guaranteed because each round can only add inputs (never
remove them), and the UTxO set is finite.

```mermaid
flowchart TD
    A["Estimate fee"] --> B["Run coin selection"]
    B --> C["Recompute change outputs"]
    C --> D{"Fee stabilized?"}
    D -- "No" --> A
    D -- "Yes" --> E["Proceed to validation"]
```

## Module organization

The library is organized into three layers:

### Core types

- **`Primitive`** — lightweight value types (coin, token bundle,
  address) inlined from `cardano-wallet-primitive`, bridging to ledger
  types via `Primitive.Convert`
- **`Tx`** — transaction/PParams types, serialization, key witness
  counting, minimum-ada computation
- **`TxWithUTxO`** — a transaction paired with its resolved UTxO context
- **`Eras`** — era definitions (`RecentEra` covering Conway/Dijkstra)

### Balancing logic

- **`Balance`** — the main `balanceTx` function and error types
- **`Balance.CoinSelection`** — adapter between ledger types and the
  `cardano-coin-selection` library
- **`Balance.Surplus`** — distributing fee surplus between padding and
  change
- **`Balance.TokenBundleSize`** — assessing whether token bundles fit
  in a single output

### Utilities

- **`SizeEstimation`** — predicting serialized transaction size
- **`Redeemers`** — assigning script redeemer indices
- **`Sign`** — signing-related size/fee estimation and witness counting
  (`estimateSignedTxSize`, `estimateSignedTxMinFee`, `KeyWitnessCounts`)
- **`TimeTranslation`** — slot/time conversion from epoch info
- **`UTxOAssumptions`** — assumptions about UTxO script types for size
  estimation

```mermaid
graph TD
    subgraph Core["Core types"]
        Primitive
        Tx
        TxWithUTxO
        Eras
    end
    subgraph Balancing["Balancing logic"]
        Balance
        CoinSelection["Balance.CoinSelection"]
        Surplus["Balance.Surplus"]
        TokenBundleSize["Balance.TokenBundleSize"]
    end
    subgraph Utilities
        SizeEstimation
        Redeemers
        Sign
        TimeTranslation
        UTxOAssumptions
    end
    Balance --> CoinSelection
    Balance --> Surplus
    Balance --> TokenBundleSize
    Balance --> SizeEstimation
    Balance --> Redeemers
    Balancing --> Core
    Utilities --> Core
```

## Era support

The library uses a `RecentEra` GADT to support the two most recent eras
— Conway and Dijkstra — so the same code can construct transactions on
either side of a hard fork. All era-specific logic is isolated in `Eras`
and pattern-matched where needed, keeping the core balancing algorithm
era-polymorphic. (Babbage and earlier are modelled as non-recent eras;
serialization round-trip tests still cover Babbage golden fixtures for
backwards compatibility.)

## Transaction format and sub-transactions

`serializeTx` and `deserializeTx` use the format a node accepts from a
wallet. In Dijkstra the ledger's own transaction encoding is the format a
block holds, which is not the one to submit.

A Dijkstra transaction can carry sub-transactions. `balanceTx` refuses
such a transaction before any other check, naming the sub-transactions,
because it does not balance them. `updateTx` keeps their IDs, their order
and their body, witness and auxiliary data bytes. The array around those
parts is written in the canonical form, so a sub-transaction encoded
otherwise by its producer changes in that array only.

## Scripts counted

A transaction takes a script from its witness set, from the reference
script of a spent or reference input and, since Dijkstra, from one of the
outputs it creates. The script integrity hash takes its Plutus languages
from the scripts of the witness set and from every other script the ledger
finds for a need of the final transaction; `countedScripts` gives them. A
script found twice counts once.

The key witness estimate counts the native signatures of the scripts known
before coin selection: those of the witness set, of a reference input, of a
spent input the partial transaction names and, in Dijkstra, of an output it
contains. It assumes one signature for every key named, unless
`timelockKeyWitnessCounts` gives the count.

Supply a needed script in one of those places. For a script that only
arrives with an input that coin selection picks, the automatic signature
estimate is skipped. Its reference script bytes are still charged and a
count in `timelockKeyWitnessCounts` still applies, but the transaction may
pay too low a fee, or lack the script when another input is picked. Supply
every reference input in `extraUTxO` or the wallet UTxO: a missing one can
go unreported, although Plutus evaluation may report it.

These results are checked against the ledger's hash and minimum fee
functions; nothing here submits to a node.
