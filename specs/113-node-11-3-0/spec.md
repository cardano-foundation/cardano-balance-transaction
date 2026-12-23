# Spec: node 11.3.0 port

Base: `85a41f65195ea7849279f2f56ed975aa40b5d65e` (node 11.2.4) with the fix of issue 54. Target:
cardano-node 11.3.0 (prerelease, `7dbbe7a9`), cardano-ledger `3fba378154`.

## User stories

- A wallet built against node 11.3.0 balances Conway and Dijkstra transactions
  with the same results as before.
- A wallet submits the bytes `serializeTx` returns, in both eras.
- A wallet handed a transaction that carries sub-transactions gets a named
  refusal, never a transaction that is wrongly balanced.

## Upstream facts this rests on

| Fact | Source |
|---|---|
| `AssetName`'s constructor is hidden; `mkAssetName` fails above 32 bytes; its representation is `ByteArray` | `Mary/Value.hs:112-142` |
| Shelley to Conway: the transaction codec lives on `MempoolTx`, bytes unchanged | ledger changelogs, `Cardano.Ledger.MempoolTx` |
| Dijkstra `Tx TopTx` now encodes and decodes the block format `[body, wits, aux/nil, is_valid]`. On the base it encoded the mempool format `[body, wits, aux/nil]` and read that and the legacy `[body, wits, true, aux/nil]`. Both are now on `MempoolTx DijkstraEra` | `Dijkstra/Tx.hs`; base version at ledger `95b369053f` |
| `sizeTxF` for Dijkstra is the sum of the memoized parts plus one | `Core.hs:201` |
| The value balance of a Dijkstra parent includes its children's inputs, outputs, deposits, mint and direct deposits. An input missing from the given UTxO counts as nothing | `Dijkstra/UTxO.hs` |
| Execution units are evaluated for the parent's redeemers only | `Alonzo/Plutus/Evaluate.hs:314` |
| `upgradeTimelock` is deprecated for `upgradeNativeScript`, which keeps the script's original bytes | `Dijkstra/Scripts.hs:437` |

## Requirements

- **dependencies-match-node**: index-states, the CHaP revision and every
  `cardano*`, `ouroboros*` and `plutus*` package version equal those of node
  11.3.0, for the packages both plans contain. Every ledger dependency stays
  bounded. No package resolves to a lower version than on the base.
- **asset-names-converted-exactly**: a name of 0 to 32 bytes converts to the
  ledger and back unchanged. A longer name is never truncated, dropped or
  replaced. `toLedgerAssetName` reports it as `Nothing`. `updateTx` checks the
  outputs it is given before converting them and returns a typed error, after
  the existing one for key witnesses. The converters that return plain values
  require valid names, say so in their documentation, and stop through one
  private helper otherwise. `balanceTx` cannot reach that helper with a long
  name, because every name it handles comes from the ledger.
- **submission-format-kept**: in both eras `serializeTx` returns the same bytes
  as on the base, and `deserializeTx` accepts and refuses the same envelopes.
  For Dijkstra this is the mempool format, not the block format. The ledger
  itself now refuses some malformed bodies, such as an empty guard set; that is
  not worked around.
- **balancing-unchanged**: for Conway and Dijkstra, balancing, selection,
  assets, fees, size estimates, minimum ada, redeemers, execution units and
  script integrity hashes keep the results of the base. The existing tests and
  golden files are the contract and are not edited.
- **used-scripts-counted**: scripts count as in the fix of issue 54, which this
  work is placed on: every needed script the ledger finds in the final
  transaction counts in the script integrity hash, and the signatures of a
  native one count in the fee when its source is known before selection. In
  Dijkstra the ledger now also finds a needed script in the transaction's own
  new outputs, and an output the caller supplied is such a source. A script
  that only arrives with an input chosen by selection keeps the fee of the base.
- **size-estimate-kept**: the estimated signed size stays the ledger's fee
  size, which the ledger also checks against its limit. With exact key witness
  counts, the signed submission is never larger than the estimate in Dijkstra,
  and larger by exactly the validity byte in Conway, as on the base.
- **sub-transactions-refused**: `balanceTx` on a Dijkstra transaction with one
  or more sub-transactions fails with a dedicated `ErrBalanceTx` constructor
  naming the sub-transactions, before any other check or work. Transactions
  without them, and all Conway transactions, are not affected.
- **sub-transactions-untouched**: `serializeTx` and `deserializeTx` return a
  CLI-made parent byte for byte. `updateTx` with a real change keeps the IDs, the order
  and the body, witness and auxiliary bytes of every sub-transaction, and the
  whole of each one when it is canonically encoded, as the CLI does.
- **contents-preserved**: balancing keeps what the caller supplied: script
  witnesses, datums, auxiliary data and, in Dijkstra, guards, direct deposits
  and account balance intervals. Existing key witnesses are still refused by
  the existing error. Direct deposits are paid for by the balanced result.
- **wallet-scripts-keep-their-hash**: a script supplied through `TxUpdate` gets
  the same hash in Dijkstra as in Conway.
- **total-and-closed**: apart from the private helper `requireLedgerAssetName`,
  no new partial function, `error`, wildcard era branch,
  suppressed warning, skipped or pending test, or altered existing assertion.

## Evidence rules

- The sub-transaction fixture comes from cardano-cli 11.9.0.0 or node 11.3.0,
  with its provenance and expected IDs beside it. A fixture made by editing
  genuine bytes says so.
- Expected bytes come from raw fixtures or the base version, not from a round
  trip of the code under test alone.

## Not in scope

Building, signing or balancing batches, sponsorship, a block-format codec,
redeemers for guard scripts, and witness estimates for voters (missing on the
base as well).
