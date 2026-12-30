# Design: transactions in the Conway or the Dijkstra format

Status: option B with the library's existing patterns. The steps at the end are built. Nested transactions are built too.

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
- **Features are bound to a Plutus version in the types, like votes and proposals to V3.** Guards, direct deposits and balance checks need `VersionIsGreaterOrEqual v 'PlutusV4`, so they can not be combined with a V1 to V3 script.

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

## Nested transactions

A transaction can carry other, already signed transactions. The network accepts all of them or none. The rules are those of [CIP-0118](https://github.com/cardano-foundation/CIPs/tree/master/CIP-0118) and of the ledger. We add none of our own, and leave checks to the ledger's code where it has them.

### Rules

- The bundle has to balance, not each transaction in it. So an inner transaction can be an offer, or leave its fee and minimum ada to others.
- Inner transactions have no fee, no collateral and no transactions of their own. The outer one pays the fee, and provides the collateral for every script. If a script fails, only the collateral is taken.
- Every transaction needs an input of its own. Every input must exist before the bundle, and only one part can spend it.
- Scripts are shared: a script in the witnesses, inputs, reference inputs or outputs of one part can be used by all. None may be in the witnesses if a part carries it as a reference script. Datums are not shared, but the outer transaction may have extra ones for the outputs and reference inputs of the inner ones, unless it runs a V1 to V3 script.
- An inner transaction can name guards that the outer one must have (`requiredTopLevelGuards`): with a datum for a Plutus script, without one for a key or a simple script. Whoever builds the outer transaction adds them, with the redeemers. Only these guards see the whole bundle.
- Inner transactions run Plutus V4 and simple scripts only.
- If the outer transaction runs a V1 to V3 script, it has to balance by itself, the inner ones have to balance each other, and the outer one can not use the features that are new in Dijkstra. The CIP says this in "Using older PlutusV1 - PlutusV3 scripts". Its section "New version" excludes such scripts next to inner transactions, but the ledger implements the former, and `Test.Privnet.PlutusVersions` shows that a node accepts it.
- The size limit counts the whole bundle.
- The outer transaction can have conditions on account balances before the bundle (`startingAccountBalanceIntervals`).

### Interface

- `GYSubTxBody` and `GYSubTx` (signed), with CBOR and hex functions. They are not a `GYTx`, because they can not be submitted alone.
- `mustHaveSubTx :: GYSubTx -> GYTxSkeleton v`, for every version, see the rules.
- `buildSubTxBody given wanted skeleton`: `given` is what the inner transaction leaves over for the others, and `wanted` is what it lacks. Coin selection and change work as usual, as if there were one more output with `given` and one more input with `wanted`. We calculate the script budgets, because they are part of what is signed. A script sees the position of its transaction in the bundle. That is not known yet, so the budget is the one for the first position.
- `subTxBalance` shows what an inner transaction leaves over or lacks. The builder pays what is missing without asking, so whoever carries the transaction of someone else should check it.
- `mustHaveTopLevelGuard` for inner transactions, and `mustHaveStartingAccountBalance` for outer ones.
- `obtainTxBodyContentBuildTx` keeps inner transactions as they are.
- The mempool functions count the inputs of inner transactions as spent and list their outputs.
