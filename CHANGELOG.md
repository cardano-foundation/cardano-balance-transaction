# Changelog

## Unreleased

Moves to the dependency set of `cardano-node` 11.3.0.

### Changed

- `serializeTx` and `deserializeTx` keep the format a node accepts from a
  wallet. For Dijkstra this is not the block format, which the ledger's own
  transaction encoding now produces.
- `Primitive.Convert.toLedgerAssetName` returns `Maybe`: the ledger holds
  asset names of at most 32 bytes.
- `updateTx` returns `ErrUpdateTxAssetNameTooLong` for an output with a
  longer name. `ErrBalanceTx` has the matching
  `ErrBalanceTxAssetNameTooLong`, which `balanceTx` does not return.
- The converters that return plain values require names of at most 32
  bytes.
- `balanceTx` refuses a transaction that carries sub-transactions, with
  `ErrBalanceTxSubTransactionsNotSupported` naming them.
- In Dijkstra a needed script in one of the transaction's own new outputs
  is counted too: its language in the script integrity hash and, for an
  output the caller supplied, its native signatures in the fee.

### Fixed

- `balanceTx` counts a needed script that is only in the reference script
  of a spent input or a reference input: its language goes into the script
  integrity hash and its signatures into the fee. Before, the result could
  be a transaction the ledger rejects
  ([#54](https://github.com/cardano-foundation/cardano-balance-transaction/issues/54)).
- Such native scripts are now estimated like those in the witness set,
  with one signature for every key named. Some transactions that were
  valid before therefore get a higher fee, for instance with any-of or
  m-of-n scripts. `timelockKeyWitnessCounts` sets the exact count.
- Supply a needed script in the witness set, through an input that the
  partial transaction names or, in Dijkstra, in an output it contains. If
  it can only arrive with an input that coin selection picks, the
  transaction may lack the script or pay too low a fee.
- Supply every reference input in the UTxO. A missing one can go
  unreported, although Plutus evaluation may report it.

### Added

- `subTransactionIds` in `Cardano.Balance.Tx.Tx`.

## 0.1.0

Initial release. Extracted from
[cardano-wallet](https://github.com/cardano-foundation/cardano-wallet)
`lib/balance-tx/`.
