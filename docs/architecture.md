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

Supply a needed script in the witness set, or through an input that the
partial transaction names. For a script that only arrives with an input
that coin selection picks, the automatic signature estimate is skipped.
Its reference script bytes are still charged and a count in
`timelockKeyWitnessCounts` still applies, but the transaction may pay too
low a fee, or lack the script when another input is picked. Supply every
reference input in the UTxO: a missing one can go unreported, although
Plutus evaluation may report it.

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
