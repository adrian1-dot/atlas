# TODO

## Node 12 bump, cleanup and Plutus V4

### 1. Bump to the cardano-node 12 packages
- [x] Resolve `cardano-api` 12.0 on GHC 9.6.5
- [x] Drop the grapesy, `cardano-addresses` and `blockfrost` git pins and all version constraints
- [x] Move the private-testnet helpers to `atlas-cardano:privnet`; remove `clb`
- [x] Build the dependencies
- [x] Fix the library: `cardano-api` changes, grapesy keep-alive settings, OpenAPI conversion
- [x] Fix the privnet sub-library and the tests; replace the `clb` values in `GYTxBody.hs`
- [x] Port the deleted fee-tracking and reference-input tests to the private testnet
- [x] Add a test: protocol version 12 parameters are accepted and output stays in Conway format
- [x] No compiler warnings: fix them all, then make every warning an error in this repo's builds and CI
- [x] Build and test with optimisation on (the check builds so far run without it)
- [x] Move `cabal` to 3.12.1 everywhere: 3.10.1 can't build `io-classes`
- [x] CI: turn the commented-out test steps back on, build with our GHC 9.6.5 and `cabal` 3.12.1, and make tests that need provider keys skip without them
- [x] CI: secp256k1 0.3.2 and blst 0.3.14, as node 12 uses. CI installed both and built everything with them

### 2. Provider cleanup
- [x] Remove `GYBlockfrost` (blockfrost.io is shutting down), its `{ blockfrostKey }` config form and `networkIdToProject`
- [x] Keep `GYBlockfrostCustom` (`{ blockfrostUrl, maybeBlockfrostKey? }`) and the shared query code; `blockfrost-client` stays
- [x] Update `isBlockfrost`, config docs, tests and changelog; an old key-only config gets a clear error
- [x] Replace the repeated 13-part provider block in `GYConfig.hs` with one shared record, only if it stays simple
- [x] Move test code (`tasty`, `hedgehog`, ledger test packages) out of the main library
- [x] Replace crashes with proper errors: Blockfrost, Maestro and Ogmios (about 30 calls each, not fixed upstream); in UTxO-RPC one live call, the asset lookup given ADA
- [x] Bring in upstream fixes after the bump: `scriptHashFromPlutus`, governance queries, Ogmios 6.14, exported exceptions
- Sentry, the database types and the examples stay: this is a general-purpose package

### 2b. UTxO-RPC
- [x] Follow the standard's paging in `searchUtxos` (`next_token` / `start_token`)
- Not in this plan: v1beta and v1 support. That comes after the upstream Haskell `utxorpc` package offers them

### 3. Remove the hardcoded chain values (needs Dolos v2)
- [x] Private networks: era history and V3 cost model come from the server. The public networks keep the hardcoded era histories: their past does not change
- Set aside, the copy stays. V3 cost model: compare Dolos v2's answer with the live chain on preprod and mainnet, then drop the copy. Until then the copy is used at protocol version 12 too: if the network updates the V3 cost model, it rejects every V3 script transaction that we build for preprod and mainnet from UTxO-RPC parameters
- [x] Simple scripts with a guard over UTxO-RPC: v1alpha has no field for guards, so they are read from the bytes of the output. Not checked against a real server yet

### 4. Plutus V4, output format selectable
- [x] Support the Dijkstra era next to Conway, with its new parameters and fee rules
- [x] First: read V4 reference scripts from UTxO-RPC, because one such UTxO failed the lookup for its whole address
- [x] Follow the ledger's era in the local node provider (queries, chain sync), whatever format we write. The private-testnet suite passes in both eras; its CI step (`PRIVNET_ERA=dijkstra`) can only be proven by a push
- [x] Format of the output: `GYEra` as a setting of the builder, Conway by default, see `DIJKSTRA_DESIGN.md`
- [x] V4 scripts in Dijkstra transactions: cost models, redeemers (types, reference scripts and blueprints are done)
- [x] Test on a private testnet; submitting through Dolos waits until it accepts Dijkstra-format transactions

### 5. The other Dijkstra features
- [x] Guards: key and script guards in the transaction builder, with their redeemers. Also simple scripts with a guard
- [x] Direct deposits and account balance checks, including balancing
- [x] Nested transactions as in CIP-0118: build, balance, sign and calculate fees across the bundle, see `DIJKSTRA_DESIGN.md`
- [x] V1-V3 scripts can't be combined with script guards, required top-level guards, direct deposits and balance checks: `VersionIsGreaterOrEqual v 'PlutusV4`, like votes and proposals do for V3. The ledger allows them next to key guards, and next to nested transactions as long as they run in the top-level transaction (`guardDijkstraFeaturesForPlutusV1toV3`, `transFailUnsupportedScriptInSubTx`)
- [x] Private-testnet test for each feature

Open items tracking upstream Dolos/UTxO-RPC behavior this provider works around. Referenced from `src/GeniusYield/Providers/UtxoRpc.hs`.

## Not implemented: staking/governance state queries

`gyGetStakeAddressInfo`, `gyGetDRepState`, `gyGetDRepsState`, `gyGetStakePools`, and `gyGetProposals` (`GYConfig.hs:570-584`) all throw on call -- not a bug or a workaround, a genuine protocol gap. Checked exhaustively against every Request/Response message in UTxO-RPC's `SyncService`/`QueryService`/`SubmitService`/`WatchService`: none of them expose stake-address reward-account balance, the current DRep registry, the pool registry, or active governance proposals. There's nothing upstream to file or wait on here -- this would need a new UTxO-RPC spec message, not a Dolos fix.

Fine as long as nothing calls these (this provider doesn't build staking/governance transactions). A landmine for any future caller that does need them.

## Degenerate empty `Datum` message on outputs with no datum

`pallas-utxorpc`'s `map_tx_datum` always emits a `Datum` submessage for a UTxO, even when the UTxO has no datum at all -- it sets `hash = []` and `payload = None` in that case, rather than omitting the field. A real datum hash is always 32 bytes, so `convertDatum` special-cases "empty hash + no payload" as `GYOutDatumNone`.

Once this is fixed upstream (Dolos should stop emitting the degenerate message), the empty-hash special case in `convertDatum` can be dropped -- the `Nothing` branch would then only ever mean "genuinely no datum" via the payload field's own absence.

Filed upstream: `txpipe/dolos#1330`.

## `ReadEraSummary` doesn't return the full historical era table

Dolos before 2.0 only lists the eras that it has processed itself, over gRPC and Ogmios. Fixed for the public networks in 2.0.0-beta.1 (`txpipe/dolos#1331`). We do not ask for the eras of mainnet, preprod and Preview: `GeniusYield.GYConfig.utxoRpcNetworkEraHistory` has them, and the past does not change. For any other network, `convertEraHistory` in `UtxoRpc.hs` takes the eras that the server lists. It does not use their names, because Dolos calls every era after protocol version 10 `unknown` (seen in 1.6.7 and 2.0.0-beta.5).

## `ReadParams` (and minibf's `/epoch/*/parameters`) return the wrong effective PlutusV3 cost model

Dolos derives the "effective" cost models for the current epoch from the wrong protocol state -- confirmed on both its gRPC/UTxO-RPC `ReadParams` and its minibf REST `/epochs/{n}/parameters` (same underlying bug, not gRPC-specific). Measured against real preprod 2026-09-11 (protocol version 11, PlutusV3 = 350 parameters, cross-checked via Maestro and Koios `epoch_params`):

| Source | protocol_major_ver | PlutusV3 param count |
| --- | --- | --- |
| Dolos gRPC (`ReadParams`) | 10 | 251 (= genesis-baked value, byte-identical to `input-output-hk/cardano-configurations`' immutable preprod genesis) |
| Dolos minibf REST | 10 | 297 (a third, still-wrong value) |
| Real network | 11 | 350 |

This is upstream `txpipe/dolos#1274` ("minibf: return the effective Plutus cost models from `/epoch/*/parameters` endpoints"), closed on 2026-10-19. That issue is minibf-only; the gRPC `ReadParams` symptom above is a separate code path with its own wrong value, filed separately as `txpipe/dolos#1329` and closed on the same day. Both were closed without a confirmed fix: upstream could not reproduce them with 2.0.0-alpha0 and another patch. On Preview, minibf of 2.0.0-beta.6 returns the same Plutus V3 model as Koios, and transactions built with the one from gRPC were accepted. Preprod and mainnet are not compared yet. Preprod measurement and the minibf-on-preprod correction were added as a comment on `#1274`.

Worked around client-side: `preprodPlutusV3CostModel`/`mainnetPlutusV3CostModel` (`Providers/Common.hs`), threaded through `utxoRpcNetworkPlutusV3CostModel` (`GYConfig.hs`) and `convertCostModels` (`UtxoRpc.hs`) to override just the PlutusV3 field on preprod and mainnet. Preview and private networks use the one of the server. PlutusV1/V2 are left sourced live from Dolos (not confirmed affected). Once a Dolos release with the fixes gives the right answer for preprod and mainnet, remove the override and let `convertCostModels` derive PlutusV3 from the live `ReadParams` response like V1/V2 already do.
