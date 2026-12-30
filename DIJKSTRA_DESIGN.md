# Design: transactions in the Conway or the Dijkstra format

Status: option B with the library's existing patterns. The steps at the end are built. Nested transactions are not.

## Why

Since the Dijkstra hard fork, a network accepts transactions in two formats. The Conway format keeps working. Plutus V4 scripts, guards, direct deposits, balance checks and nested transactions only exist in the Dijkstra format. Mainnet has not forked yet and accepts Conway only.

## What was mixed up before

`ApiEra = ConwayEra` stood for three different things:

1. **The era of the ledger**: local node queries, protocol parameters, chain sync.
2. **The format that we write**: the transaction builder.
3. **The formats that we read**: `txFromCBOR`, `txBodyFromCBOR`, the mempool.

Two of them were wrong on a network that has forked, whatever we write: `queryConwayEra` asked the node for the wrong era and failed, and `chainSyncCallback` skipped Dijkstra blocks, so `lciWaitUntilSlot` never returned.

## Step 1: follow the ledger's era (needed with every option)

- Ask the node for its current era and send queries in that era.
- Handle blocks of both eras in the chain sync.
- Protocol parameters are either Conway or Dijkstra parameters. Dijkstra ones can be cut down to Conway ones, not the other way around, because the new values are unknown.
- Read transactions of both formats.

## Step 2: choose the format that we write

### Option A: the era as a type parameter

`GYTx era`, `GYTxBody era`, `GYTxSkeleton era v`.

- Good: the compiler rejects a V4 script in a Conway transaction.
- Bad: nearly every signature changes, here and in every program that uses Atlas. The format has to be known when the program is compiled, but it depends on the network.

### Option B: the era inside the value (chosen)

`GYTx` and `GYTxBody` stay plain types that carry their era. It uses the two patterns that the library already has:

- **The format is a runtime value, like in the move from Babbage to Conway.** `GYEra = GYConway | GYDijkstra` comes back as a field of `GYTxExtraConfiguration`, Conway by default. It can go again once every network has forked.
- **Features are bound to a Plutus version in the types, like votes and proposals to V3.** Guards, direct deposits, balance checks and nested transactions need `VersionIsGreaterOrEqual v 'PlutusV4`, so they can not be combined with a V1 to V3 script.

The version `v` of a skeleton can not choose the format: it is only a minimum, so a `'PlutusV2` skeleton may have V4 scripts too.

- Good: programs that only use Atlas types keep compiling, and one program can serve mainnet and preview.
- Bad: a V4 script or a Dijkstra feature in a Conway transaction is an error when the transaction is built, not when the program is compiled. For V4 scripts that is `GYBuildTxPlutusV4NotSupported`, which we already have.
- Breaks: `txToApi`, `txBodyToApi`, `ApiProtocolParameters`, the two body content mappers in `GYTxExtraConfiguration`, and the errors that contain Conway types.

### Option C: replace Conway with Dijkstra

- Good: the least code.
- Bad: no transactions on mainnet until it has forked, and none through Dolos until it accepts the format.

## How B is built

1. The builder moves to `cardano-api`'s new `Cardano.Api.Experimental.Tx`, which has one body type for both eras, with guards, direct deposits and nested transactions. It replaces the deprecated `TxBodyContent`. The output stays Conway, and the tests must show the same transactions and fees as before.
2. `GYEra` becomes a setting of the builder, and `GYTx` and `GYTxBody` carry it.
3. V4 witnesses, cost models and redeemers, in Dijkstra transactions only.
4. The private-testnet suite runs on a Conway and on a Dijkstra network. The existing tests use the Conway format on both, and `Test.Privnet.Dijkstra` the Dijkstra format.
5. Guards, direct deposits and balance checks are one value, `GYTxDijkstraFeatures`, in the skeleton and in the builder. The Conway format refuses them with `GYBuildTxDijkstraFormatNeeded`, and also every simple script with a guard, even one that is only a reference script.
