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

## Nested transactions (proposal, not built)

A transaction can carry other, already signed transactions. The network accepts all of them or none. If a script of an inner transaction fails on chain, the outer one loses its collateral, so whoever includes a foreign transaction should run its scripts first. Two uses stand out:

- **Offers:** Alice signs "I give 100 tokens and want 50 ada". Anyone can put that into their own transaction and pay the 50 ada.
- **Paid fees:** a user without ada signs a transaction, and somebody else puts it into theirs and pays the fee.

### What the ledger does

- Only the sum has to balance, not each transaction.
- Inner transactions have no fee, no collateral and no transactions of their own. The outer one pays the fee and the collateral for all.
- Every inner transaction needs at least one input of its own.
- Every input must exist before the whole bundle, so one part can not spend an output of another part. Two parts can not spend the same output.
- Inner transactions run Plutus V4 and simple scripts only (`UnsupportedScriptInSubTx`).
- Whether the outer one may run V1 to V3 is unclear. CIP-0118 says in "New version" that a transaction with inner ones can not, and describes in "Using older PlutusV1 - PlutusV3 scripts" a special mode in which it can. The ledger implements that mode, and a node 12 accepts such transactions (`Test.Privnet.PlutusVersions`). We still take the strict reading for now: V4 only.
- An inner transaction can name guards that the outer one must have (`requiredTopLevelGuards`): with a datum for a Plutus script, without one for a key or a simple script.
- A script may be in the witnesses only if no part of the bundle carries it as a reference script.
- The outer transaction can have conditions on account balances before the bundle (`startingAccountBalanceIntervals`).

`cardano-api` balances the outer transaction with finished inner ones inside. It neither balances an inner transaction nor calculates its script budgets. That part would be ours, and it has to happen before the inner transaction is signed.

### Proposed interface

- `GYSubTxBody` and `GYSubTx` (signed), with CBOR and hex functions. They are not a `GYTx`, because they can not be submitted alone.
- `buildSubTxBody given wanted skeleton`: `given` is what the inner transaction leaves over for the others, and `wanted` is what it lacks. Coin selection and change work as usual, as if there were one more output with `given` and one more input with `wanted`. With both empty, it balances on its own, and the outer transaction only pays the fee. It always selects at least one real input.
- `mustHaveSubTx :: GYSubTx -> GYTxSkeleton v`, for V4 skeletons. The balancing of the outer transaction then covers what the inner ones give and want.
- `mustHaveTopLevelGuard` for inner transactions and `mustHaveStartingAccountBalance` for outer ones, both for V4 skeletons.
- `obtainTxBodyContentBuildTx` keeps finished inner transactions as they are.

### Also needed, whoever builds the transaction

The mempool functions only look at the outer transaction. They have to count the inputs of inner transactions as spent and list their outputs. Otherwise the builder can pick a UTxO that a waiting transaction already spends.

### Steps

1. Read: the mempool functions, and functions that list the inner transactions of a `GYTxBody`.
2. Carry: `mustHaveSubTx` with a finished inner transaction, including balance, fee, collateral, rebuilding, and leaving out scripts that another part of the bundle carries.
3. Build: `buildSubTxBody` with coin selection, script budgets and signing.
4. Top-level guards and starting balances.

Each step gets unit tests and a test on the private Dijkstra network.
