# Plan: node 11.3.0 port

1. **node-port**: the inherited dependency changes, reviewed, plus the source
   changes they force. Both transaction codecs go through `MempoolTx`, which
   has instances in both eras and keeps the base's formats. `serializeTx`
   writes what a wallet submits; a block format is not needed here.
2. **sub-transaction-refusal**: the guard in `balanceTx`, tests with a genuine
   nested transaction, documentation.

Refusal rather than support: the balance would need every child input in the
UTxO given by the caller, selection could pick an input a child already
spends, and children's refunds, collateral and scripts are outside what
`PartialTx` can describe.

Each commit builds and passes all tests. Constraints: constitution I (no new
heavy dependency), II (ledger types), III (era branches match on `RecentEra`),
V (existing assertions unchanged).

`flake.nix` `indexState` selects developer tools only and stays.
