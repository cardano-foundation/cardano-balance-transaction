# Changelog

## Unreleased

- `balanceTx` counts a needed script that is only in the reference script
  of a spent input or a reference input: its language goes into the script
  integrity hash and its signatures into the fee. Before, the result could
  be a transaction the ledger rejects
  ([#54](https://github.com/cardano-foundation/cardano-balance-transaction/issues/54)).
- Such native scripts are now estimated like those in the witness set,
  with one signature for every key named. Some transactions that were
  valid before therefore get a higher fee, for instance with any-of or
  m-of-n scripts. `timelockKeyWitnessCounts` sets the exact count.
- Supply a needed script in the witness set, or through an input that the
  partial transaction names. If it can only arrive with an input that coin
  selection picks, the transaction may lack the script or pay too low a
  fee.
- Supply every reference input in the UTxO. A missing one can go
  unreported, although Plutus evaluation may report it.

## 0.1.0

Initial release. Extracted from
[cardano-wallet](https://github.com/cardano-foundation/cardano-wallet)
`lib/balance-tx/`.
