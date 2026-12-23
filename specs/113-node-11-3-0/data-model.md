# Data

- `ErrBalanceTx era` gains `ErrBalanceTxSubTransactionsNotSupported (NESet TxId)`:
  the IDs of the sub-transactions found, never empty.
- `ErrUpdateTx` gains `ErrUpdateTxAssetNameTooLong AssetName`: the first name
  over 32 bytes, as the caller gave it (the wallet's `AssetName`).
- `ErrBalanceTx era` gains `ErrBalanceTxAssetNameTooLong AssetName`, so that
  every `ErrUpdateTx` maps to a typed error. `balanceTx` is not expected to
  return it.
