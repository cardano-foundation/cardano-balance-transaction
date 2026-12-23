# Dijkstra transactions with sub-transactions

Made with `cardano-cli` 11.9.0.0 and `cardano-node` 11.3.0, both at git
revision `7dbbe7a9` (see `versions.txt`), on a local test network. The
signed transactions are kept as the CLI wrote them.

| File | What it is |
|---|---|
| `nested-parent.signed.json` | parent with two sub-transactions, rich then plain (`order`) |
| `no-outputs-parent.signed.json` | parent with no outputs and one sub-transaction, plain |
| `child-rich.signed.json`, `child-plain.signed.json` | the signed sub-transactions on their own |
| `metadata-tx.signed.json` | transaction without sub-transactions, with auxiliary data |
| `parent.id`, `noout.id`, `metadata-tx.id` | IDs from `cardano-cli dijkstra transaction txid` |
| `rich.id`, `plain.id` | sub-transaction IDs |
| `rich.utxo.json`, `plain.utxo.json` | the node's outputs, listed under those sub-transaction IDs |
| `inputs.txt` | inputs and addresses used |
| `policy.script`, `multisig.script` | native scripts, hashed with `cardano-cli hash script` |

`cardano-cli` 11.9.0.0 does not compute the ID of a sub-transaction
envelope, so `rich.id` and `plain.id` are the IDs under which the node
listed their outputs.

Script hashes:

- `policy.script`: `ef2c9d2dac7aa2d46c4fd57807a394dd7bf7f9dea8004f80d330d0a4`
- `multisig.script`: `0fe108461eb55e73aff325d9f1da7c39a2be0772a1c36e2c49dc00fe`
