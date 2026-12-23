# Submission format expected bytes

`dijkstra-previous.txt` holds, for each signed transaction under
`../signedTxs` that the previous release could read as a Dijkstra
transaction, the file name and the bytes that release's `serializeTx`
wrote for it.

Produced from commit 85a41f6 (ledger pins of cardano-node 11.2.4) by
reading each fixture with `deserializeTx` and writing it with
`serializeTx`. Fixtures 42, 116, 117 and 118 are absent: that release
could not read them as Dijkstra transactions.

The file is not regenerated from the current code: it is the record of
what the previous release produced.
