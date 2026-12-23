# Functions

- `Cardano.Balance.Tx.Tx.subTransactionIds :: IsRecentEra era => Tx era -> Set TxId`,
  empty in Conway.
- `Convert.toLedgerAssetName :: AssetName -> Maybe Ledger.AssetName`.
- `requireLedgerAssetName :: AssetName -> Ledger.AssetName`, private to
  `Primitive.Convert`; precondition: at most 32 bytes.
- `serializeTx`, `deserializeTx`, `balanceTx`, `updateTx` and the other
  converters: signatures unchanged.
- `Tx.countedScripts`, from the fix of issue 54, gives the needed scripts of a
  transaction as the ledger finds them. The integrity hash and the key witness
  estimate both use it, without an era branch.
