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
- [ ] CI: update its outdated secp256k1 (`ac83be3`) and blst (0.3.11) to node 12's 0.3.2 and 0.3.14. Can only be proven by a push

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
- [ ] Follow the standard's paging in `searchUtxos` (`next_token` / `start_token`)
- Not in this plan: v1beta and v1 support. That comes after the upstream Haskell `utxorpc` package offers them

### 3. Remove the hardcoded chain values (needs Dolos v2)
- [ ] Era history: restore `utxoRpcEraHistory`, accept 7 or 8 eras, handle preview's zero-length eras
- [ ] V3 cost model: compare Dolos v2's answer with the live chain on preprod and mainnet, then drop the copy. Until then the copy is used at protocol version 12 too: if the network updates the V3 cost model, it rejects every V3 script transaction we build from UTxO-RPC parameters
- [ ] Simple scripts with a guard over UTxO-RPC: v1alpha has no field for guards, so a lookup probably fails for the whole address of such a UTxO. Check what Dolos sends, and read the script from the bytes of the output if they are there

### 4. Plutus V4, output format selectable
- [x] Support the Dijkstra era next to Conway, with its new parameters and fee rules
- [x] First: read V4 reference scripts from UTxO-RPC, because one such UTxO failed the lookup for its whole address
- [x] Follow the ledger's era in the local node provider (queries, chain sync), whatever format we write. The private-testnet suite passes in both eras; its CI step (`PRIVNET_ERA=dijkstra`) can only be proven by a push
- [x] Format of the output: `GYEra` as a setting of the builder, Conway by default, see `DIJKSTRA_DESIGN.md`
- [x] V4 scripts in Dijkstra transactions: cost models, redeemers (types, reference scripts and blueprints are done)
- [x] Test on a private testnet; submitting through Dolos waits until it accepts Dijkstra-format transactions

### 5. The other Dijkstra features
- [ ] Guards: key and script guards in the transaction builder, with their redeemers. Also simple scripts with a guard: a UTxO with one as reference script makes the build crash with an `error` today (`simpleScriptFromApi`)
- [ ] Direct deposits and account balance checks, including balancing
- [ ] Nested transactions: write a short design in the repo first, then build, balance, sign and calculate fees across the batch
- [ ] V1-V3 scripts can't be combined with script guards, required top-level guards, direct deposits and balance checks: `VersionIsGreaterOrEqual v 'PlutusV4`, like votes and proposals do for V3. The ledger allows them next to key guards, and next to nested transactions as long as they run in the top-level transaction (`guardDijkstraFeaturesForPlutusV1toV3`, `transFailUnsupportedScriptInSubTx`)
- [ ] Private-testnet test for each feature

Open items tracking upstream Dolos/UTxO-RPC behavior this provider works around. Referenced from `src/GeniusYield/Providers/UtxoRpc.hs`.

## Not implemented: staking/governance state queries

`gyGetStakeAddressInfo`, `gyGetDRepState`, `gyGetDRepsState`, `gyGetStakePools`, and `gyGetProposals` (`GYConfig.hs:570-584`) all throw on call -- not a bug or a workaround, a genuine protocol gap. Checked exhaustively against every Request/Response message in UTxO-RPC's `SyncService`/`QueryService`/`SubmitService`/`WatchService`: none of them expose stake-address reward-account balance, the current DRep registry, the pool registry, or active governance proposals. There's nothing upstream to file or wait on here -- this would need a new UTxO-RPC spec message, not a Dolos fix.

Fine as long as nothing calls these (this provider doesn't build staking/governance transactions). A landmine for any future caller that does need them.

## Degenerate empty `Datum` message on outputs with no datum

`pallas-utxorpc`'s `map_tx_datum` always emits a `Datum` submessage for a UTxO, even when the UTxO has no datum at all -- it sets `hash = []` and `payload = None` in that case, rather than omitting the field. A real datum hash is always 32 bytes, so `convertDatum` special-cases "empty hash + no payload" as `GYOutDatumNone`.

Once this is fixed upstream (Dolos should stop emitting the degenerate message), the empty-hash special case in `convertDatum` can be dropped -- the `Nothing` branch would then only ever mean "genuinely no datum" via the payload field's own absence.

Filed upstream: `txpipe/dolos#1330`.

## `ReadEraSummary` doesn't return the full historical era table

Dolos's (as of 1.6.0) `ReadEraSummary` (`src/serve/grpc/v1alpha/query.rs`) only reflects whatever era-boundary records the backing node has itself locally processed since it started tracking chain state -- it does not reconstruct the full historical era table the way a full node or Blockfrost's `/network/eras` endpoint does. Dolos's own miniBF `/network/eras` route (`crates/minibf/src/routes/network.rs`, "Special, hardcoded stuff" block) already does this padding; the gRPC/UTxO-RPC and Ogmios (`src/serve/o7s_unix/statequery.rs`) interfaces do not.

Atlas' era interpreter is a fixed 7-slot (Byron..Conway) structure with no partial form, so a live response with fewer summaries can never be parsed into one. Era history for the UtxoRpc provider is, for now, supplied by the caller instead (`GeniusYield.GYConfig.utxoRpcNetworkEraHistory`, a hardcoded per-network table).

The commented-out `utxoRpcEraHistory` block above `utxoRpcSlotActions` in `UtxoRpc.hs` is the long-term replacement: once Dolos's `read_era_summary` is patched to reuse miniBF's padding logic, restore it and thread `utxoRpcEraHistory provider` into `utxoRpcGetParameters` instead of the hardcoded `Api.EraHistory`.

Filed upstream: `txpipe/dolos#1331`.

## `ReadParams` (and minibf's `/epoch/*/parameters`) return the wrong effective PlutusV3 cost model

Dolos derives the "effective" cost models for the current epoch from the wrong protocol state -- confirmed on both its gRPC/UTxO-RPC `ReadParams` and its minibf REST `/epochs/{n}/parameters` (same underlying bug, not gRPC-specific). Measured against real preprod 2026-09-11 (protocol version 11, PlutusV3 = 350 parameters, cross-checked via Maestro and Koios `epoch_params`):

| Source | protocol_major_ver | PlutusV3 param count |
| --- | --- | --- |
| Dolos gRPC (`ReadParams`) | 10 | 251 (= genesis-baked value, byte-identical to `input-output-hk/cardano-configurations`' immutable preprod genesis) |
| Dolos minibf REST | 10 | 297 (a third, still-wrong value) |
| Real network | 11 | 350 |

This is upstream `txpipe/dolos#1274` ("minibf: return the effective Plutus cost models from `/epoch/*/parameters` endpoints"), open since 2026-08-26. That issue is minibf-only; the gRPC `ReadParams` symptom above is a separate code path with its own wrong value, filed separately as `txpipe/dolos#1329`. Preprod measurement and the minibf-on-preprod correction were added as a comment on `#1274`.

Worked around client-side: `preprodPlutusV3CostModel`/`mainnetPlutusV3CostModel` (`Providers/Common.hs`), threaded through `utxoRpcNetworkPlutusV3CostModel` (`GYConfig.hs`) and `convertCostModels` (`UtxoRpc.hs`) to override just the PlutusV3 field -- PlutusV1/V2 are left sourced live from Dolos (not confirmed affected). Once both `dolos#1274` and `dolos#1329` are fixed and released, remove the override and let `convertCostModels` derive PlutusV3 from the live `ReadParams` response like V1/V2 already do.
