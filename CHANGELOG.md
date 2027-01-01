## Unreleased

* Added a UTxO-RPC (Dolos) provider, `GeniusYield.Providers.UtxoRpc`, wired in as the `GYUtxoRpc` core-config option. Supports UTxO queries (address/payment-credential/asset/ref lookups), protocol parameters, slot actions, datum lookup, transaction submission and confirmation, mempool listing, and the on-chain constitution. `GYAwaitTx`'s `confirmations` depth is not honoured over UTxO-RPC -- `WaitForTx` only reports a coarse stage, not a block-confirmation count, so any requested depth is treated as satisfied once `STAGE_CONFIRMED` is reached. Stake-address info, DRep state, stake pools, and governance proposals are left unimplemented for this provider -- UTxO-RPC exposes no RPC for any of them.
* `UtxoRpcConfig` gained three required fields -- `utxoRpcReconnectPolicy`, `utxoRpcDefaultTimeout`, `utxoRpcHTTP2Settings` -- so the integrator decides gRPC reconnection/timeout behaviour instead of it being hardcoded to grapesy's default (`DontReconnect`, i.e. a dropped connection was never retried). Use `defaultUtxoRpcConfig` to keep the old behaviour, or set these explicitly (`exponentialBackoff` is re-exported for the common retry case; anything more custom needs `grapesy` directly).
* `GYUtxoRpc` (the `GYCoreProviderInfo` constructor) gained a fourth field, `cpiUtxoRpcRetry :: Maybe GYUtxoRpcRetryConfig`, so callers can opt a `GYUtxoRpc`-configured connection into reconnect-with-backoff + a per-call timeout without hand-building `UtxoRpcConfig` themselves. `Nothing` keeps the old no-reconnect behaviour. `GYUtxoRpcRetryConfig` is plain numeric fields (not the raw grapesy types) so it stays JSON-derivable. The resulting policy (`urrcExponent`, `urrcDelayLoSec`/`urrcDelayHiSec`, `urrcDelayCapSec`, `urrcTimeoutSec`) grows exponentially and then retries indefinitely at the capped rate -- it never gives up permanently the way `exponentialBackoff`'s fixed-attempt-count policies do.
* A UTxO-RPC call that hangs on a dead-but-still-`Ready`-looking connection now fails fast with `GrpcException GrpcDeadlineExceeded` (via `callTimeout`, wired at every live call site) instead of hanging forever, and the connection is rebuilt (closed + reopened) so the *next* call gets a working one -- the failing call itself is not retried. This also goes for waiting for a transaction, which then continues on the new connection.
* Calls made while a disconnect is already known (and being retried in the background by `connReconnectPolicy`) now fail immediately with `GrpcException GrpcUnavailable` instead of blocking unboundedly on grapesy's own connection acquisition (`getConnectionToServer`, which is not bounded by `callTimeout` -- that watchdog only starts once a connection has already been obtained). A call in flight when a disconnect is detected mid-acquisition is cancelled the same way, closing the same unbounded-wait gap.
* `GYUtxoRpcRetryConfig` gained two optional fields, `urrcKeepAlivePingIntervalSec` and `urrcIdleTimeoutSec`, for HTTP/2 keep-alive pings (`utxoRpcKeepAlive` in `UtxoRpcConfig`). Both are rounded up to whole seconds. The first is how often to ping, the second how long a connection may stay silent, pings included, before it is closed. Without either, keep-alive is off. With the first only, the connection may stay silent for another 20 seconds after a ping is due.
* Upgraded to the cardano-node 12 package set (`cardano-api` 12.0, `grapesy` 1.3), so protocol parameters with protocol version 12 are accepted. Transactions are written in the Conway format by default. `cardano-addresses` must be 4.0.8 or later, so remove an older pin.
* `certificateToApi`, `certificateFromApiMaybe` and `GYInvalidCertificate` use `cardano-api`'s new `Certificate` type from `Cardano.Api.Experimental.Certificate`, for the Conway and the Dijkstra era.
* Collateral is no longer added to transactions that mint only with simple scripts: it was never needed, and `cardano-api` 12 rejects it. The same goes for Plutus policies whose amounts cancel out.
* Collateral is added when coin selection picks inputs that `gytxecUtxoInputMapper` turns into Plutus script inputs. Before, the network rejected such transactions.
* Fees cover the signatures for simple scripts that are used to mint, withdraw, vote, propose or in certificates. Before, only those for inputs were counted, and the network could reject the transaction.
* A UTxO that is locked by a script is no longer picked as collateral, because the ledger does not accept one. Without another candidate, building returns `GYBuildTxNoSuitableCollateral`.
* `obtainTxBodyContentBuildTx` works for transactions with simple scripts. It throws `GYNoUtxoAtRef` when the provider does not know one of the inputs. Before, it left the input out, and scripts could get the redeemer of another input.
* Secrets no longer show up in errors: the API key when the connection to a service with the Blockfrost API fails, and the signing key when one can not be parsed. If you log these errors, check older logs for them.
* The private testnet runs on `cardano-testnet` 12. `withPrivnet` takes a single `TestnetCreationOptions`, and it stops the nodes before it returns. `GeniusYield.Test.Privnet.Setup` no longer exports `CardanoTestnetOptions`, `TestnetNodeOptions`, `NodeLoggingFormat` and `cardanoDefaultTestnetNodeOptions`.
* `GeniusYield.Providers.LiteChainIndex`, `GeniusYield.Providers.Node.AwaitTx` and `GeniusYield.Providers.Node.Query` are exposed, because the private-testnet helpers use them.
* Private-testnet helpers moved to the public sub-library `atlas-cardano:privnet`, so the main library no longer depends on `cardano-testnet`.
* Test helpers (`GeniusYield.Test.Utils`, `GeniusYield.Test.FakeCoin`, `GeniusYield.Test.FeeTracker`) moved to the public sub-library `atlas-cardano:testlib`, so the main library no longer depends on `tasty` or the ledger's test packages. `signingKeyToLedgerKeyPair` and `signingKeyFromLedgerKeyPair` are now in its `GeniusYield.Test.KeyPair`; their payment and stake variants are gone, because these work for every kind of key.
* `addRefScript` in `GeniusYield.Test.Utils` also works for Plutus V4 scripts. It uses the Dijkstra format for them.
* Removed the `clb` emulator and `GeniusYield.Test.Clb`. `mustFailWith` in `GeniusYield.Test.Utils` replaces its `mustFail`.
* A transaction output reference with an index above 65535 is now rejected when it is parsed, and `txOutRefFromTuple` throws for one. The ledger does not allow such an index.
* `GYBlockfrostCustom` works on a network that is past the Dijkstra hard fork. Before, every query for its protocol parameters failed there.
* Atlas needs a version of `blockfrost-api` that is not on Hackage yet. Every project that uses Atlas has to copy the `source-repository-package` from our `cabal.project` into its own, also if it does not use Blockfrost. Without it, Atlas does not compile.
* Removed the provider for the hosted Blockfrost service, which is shutting down: `GYBlockfrost`, its `{ blockfrostKey }` config and `networkIdToProject`. Such a config is now rejected with a message that says what to use instead, unless it has a `blockfrostUrl` too. `GYBlockfrostCustom` still works with any other service that has the Blockfrost API.
* `GYBlockfrostCustom`: the URL is `Confidential`, and the host and path are left out of connection errors, because some services take the API key as a part of it. In JSON, the key can be called `blockfrostKey`. A URL that ends in `/api/v0` works too.
* Removed the provider for Maestro, which has shut down its API: `GeniusYield.Providers.Maestro`, `GYMaestro`, its `{ maestroToken }` config, `isMaestro` and `findMaestroTokenAndNetId`. Such a config is now rejected with a message that says so. Projects that use Atlas no longer need `maestro-sdk` in their `cabal.project`.
* Providers no longer crash on unexpected answers or on operations that they do not support. They throw the new `GYProviderException` instead, which names the provider and the value or operation. It is exported from `GeniusYield.Providers`. Protocol parameters are checked when they are queried, not when they are first used. `BlpvUnsupportedOperation` of `BlockfrostProviderException` is gone, because it is covered by that.
* UTxO-RPC: looking up UTxOs at an address or payment credential with ada as the asset now returns all of them, like the other providers do.
* Brought in from upstream Atlas:
    * The full governance state from a local node: `gyGetGovState`, `govState` and `GYGovState`. Every instance of `GYTxQueryMonad` has to define `govState`, and code that constructs `GYProviders` has to set `gyGetGovState`.
    * `scriptHashFromPlutus`, `txOutRefToPlutusV3`, `voteToPlutus`, `voteFromPlutus`, `govActionIdToPlutus` and `govActionIdFromPlutus`, and JSON instances for `GYVote` and `GYGovActionId`.
    * Support for the stake address information of Ogmios 6.14. Older versions of Ogmios no longer work for this query.
    * `BlockfrostProviderException` and `KupoProviderException` are exported.
    * A provider for Hydra heads, `GeniusYield.Providers.Hydra`. Configure it with `hydraHeadNodeUrl`, `hydraKupoUrl` and `layer1ProviderInfo`. Submitting waits until the head accepts or rejects that transaction, for a minute at most, and throws `SubmitTxException` for a rejected one. It has not been tested against a head with this version of the ledger yet.
    * `GYCoreProviderInfo` is now either `GYCoreLayer1ProviderInfo` or `GYCoreLayer2ProviderInfo`. The former constructors moved to `GYLayer1ProviderInfo`, so wrap them in `GYCoreLayer1ProviderInfo`. The JSON configs stay the same.
    * When the protocol parameters have no fees, the builder no longer looks for extra ada at first.
    * `apiHashFromPlutus`.
* `obtainTxBodyContentBuildTx` throws the new `GYUnsupportedTxBodyContent` for a transaction with Plutus scripts in its auxiliary data, because it would lose them.
* A script is left out of the witnesses if an input or a reference input of the transaction carries it too. Before, the network rejected such a transaction, for example one that mints with the script itself and spends with it by reference. The fee still counts it.
* `makeGetParameters` keeps new protocol parameters only from the first block of an epoch on. Before, it could keep those of the last epoch for a whole epoch.
* `gyGetMempoolTxs` of the local node provider returns. Before, it read the first transaction of the mempool again and again, for as long as the mempool had one.
* `LCIClient` also reads blocks from before the Conway era. Without a resume point, it starts at the first block and keeps the datums of every era in memory.
* The era histories we parse may have eight eras, including Dijkstra.
* The local node provider works on a network that is past the Dijkstra hard fork: it asks the node for its era and sends its queries in that era. `queryEra`, `queryInEra` and `queryInAnyEra` replace `queryConwayEra`, and `GYEra` is back. Proposals and `gyGetGovState` leave out the parameters that only the Dijkstra era has.
* `cardanoDefaultTestnetOptionsDijkstra` starts a private testnet that is past the Dijkstra hard fork.
* Added `PlutusV4`. Its scripts can be read, hashed, written to files, used in blueprints and looked up as reference scripts. The Conway format cannot carry them, so building such a transaction returns the new `GYBuildTxPlutusV4NotSupported`, and `scriptToApiPlutusScriptWitness`, `referenceScriptToApiPlutusScriptWitness` and `anyScriptToApiScriptInEra` throw for one. `SingPlutusVersion` has the new constructor `SingPlutusV4`.
* The transaction builder uses `cardano-api`'s new transaction type, `Cardano.Api.Experimental.Tx.TxBodyContent`, instead of the deprecated `TxBodyContent`. This switch does not change the transactions; other entries here do, for example those about collateral and fees. For code that uses these directly:
    * `gytxecPreBodyContentMapper` and `gytxecPostBodyContentMapper` map the new type. Their first argument is the era of the transaction.
    * `GYBuildTxBodyErrorAutoBalance` and `GYBuildTxFeeUtxoAdaInsufficient` contain the new `TxBodyErrorAutoBalance`, and `GYNoRedeemerForPurpose` contains a `ScriptWitnessIndex`. `GYBuildTxCollapseExtraOutError` is gone, because that step can no longer fail.
    * Collateral that would leave less than the minimum ADA in the return output is now an error when the transaction is built. Before, the network rejected the transaction.
* Transactions can be built in the format of the Dijkstra era: set `gytxecEra` in `GYTxExtraConfiguration` to `GYDijkstra`. The default stays `GYConway`, which networks accept after the hard fork too. Plutus V4 scripts work in the Dijkstra format only. The local node provider returns the protocol parameters that it needs, and so does `GYBlockfrostCustom` if the service has them, as Iagon Insight does. With the others, building returns the new `GYBuildTxDijkstraParametersMissing`.
    * `GYTx` and `GYTxBody` have the format of either era, which `txEra` and `txBodyEra` return. `txFromCBOR` and `txBodyFromCBOR` read both. `txToApi`, `txBodyToApi` and `txBodyToApiTxBodyContent` return an `InAnyShelleyBasedEra`, and `txFromApi`, `txBodyFromApi`, `makeSignedTransaction'` and `txWitToKeyWitnessApi` work for both eras.
    * `ApiProtocolParameters` is either `ConwayProtocolParameters` or `DijkstraProtocolParameters`. `conwayProtocolParameters` returns those that both eras have.
    * Guards, direct deposits and conditions on account balances: `mustBeGuardedBy`, `mustHaveDirectDeposit` and `mustHaveAccountBalance`, with the new `GYAccountBalanceRange`. They need a skeleton for Plutus V4, because the ledger does not run older Plutus scripts in the same transaction. In the Conway format, building returns the new `GYBuildTxDijkstraFormatNeeded`.
    * `buildUnsignedTxBody` and `balanceTxStep` take a `GYTxDijkstraFeatures` after the donation. Pass `mempty` to keep what you had. It is exported from `GeniusYield.Transaction.Common`. `GYTxSkeleton` has the new field `gytxDijkstraFeatures`, and `GYBalancedTx` has `gybtxDijkstraFeatures`.
    * `GYSimpleScript` has the new constructor `RequireGuard`. Before, `simpleScriptFromApi` threw for a script with a guard, and the readers for JSON and CBOR rejected one. The Conway format has no guards, so what `anyScriptToApiScriptInEra` returns for one throws when it is converted to a ledger type.
    * `obtainTxBodyContentBuildTx` returns a `GYTxBodyContent`, which carries its era.
    * The Dijkstra ledger rejects a script that is in the witnesses and also in an output of the transaction. So with its parameters, such a script is left out of the witnesses, in both formats. The fee still counts it.
    * With the parameters of a Dijkstra ledger, a transaction in the Conway format pays that ledger's price for reference scripts.
    * `txWitFromHexBS` reads witness sets with content that only the Dijkstra era knows, and keeps their signatures.
    * The constructors of `GYTx` and `GYTxBody` are exported. New: the module `GeniusYield.Transaction.BodyContent`, `protocolParametersInEra`, `eraFromExp`, `minimumGYUTxO`, `refScriptFee`, `propProcToDijkstraLedger`, `govActionStateFromDijkstraLedger` and `govStateFromDijkstraLedger`.
    * `ApiProtocolParameters` no longer has the instances of the ledger's `PParams`, such as those for JSON and CBOR. The parameters inside its constructors have them.
    * `txBodyReqSignatories` returns the key guards of a Dijkstra transaction, which replace the required signers.
    * The collateral that is reserved for a script transaction follows the Dijkstra parameters for the price of reference scripts.
    * A transaction without a validity flag is read as a Dijkstra transaction, if it is a valid one. Before, it was read as a Conway transaction. `txFromCBORInEra` reads one format only.
* Nested transactions of the Dijkstra era ([CIP-0118](https://github.com/cardano-foundation/CIPs/tree/master/CIP-0118)): a transaction can carry others that their owners have signed, and the network accepts all of them or none.
    * `buildSubTxBody` builds an inner transaction. It takes what the transaction leaves over for the others and what it lacks. There is no fee, and the budgets of its scripts are calculated. The result is a `GYSubTxBody`, which `signGYSubTxBody` turns into a `GYSubTx`. Both can be sent to others as hex or CBOR. `appendWitnessGYSubTx` adds the signatures that a wallet returned. `buildUnsignedSubTxBody` is the pure interface.
    * Whoever gets hold of a signed inner transaction can use it, until one of its inputs is spent or its validity ends. Limit that with `isInvalidAfter` and `mustHaveTopLevelGuard`.
    * `mustHaveSubTx` carries one. The builder balances the bundle, and pays the fee and the collateral for all of it. It also pays whatever the inner transaction lacks, so check `subTxBalance` after you build and before you sign if it comes from someone else.
    * `mustHaveTopLevelGuard` asks for a guard in the outermost transaction, and `mustHaveStartingAccountBalance` is a condition on an account before the whole bundle.
    * `txBodySubTxs` lists the inner transactions. `txBodyTxIns`, `txBodyUTxOs` and the other functions of a transaction body do not include them. `txBodyAllTxIns` and `txBodyAllUTxOs` do.
    * Providers that add the mempool to their answers include what inner transactions spend and create.
    * `obtainTxBodyContentBuildTx'` keeps inner transactions, and also returns the UTxOs of their inputs. For every transaction, it now keeps the datums that belong to its reference inputs. Before, it left them out.
    * `getTxBalance` includes inner transactions.
    * `GYTxSkeleton` has the new field `gytxSubTxs`, and `GYTxBuilderMonad` the new method `buildSubTxBodyWithStrategyAndExtraConfiguration`. Its default needs `MonadRandom` and `GYCoinSelectionStrategy`. A monad that wraps another one should pass it on, like the other methods. `GYBalancedTx` has the new fields `gybtxSubTxs` and `gybtxSubTxUtxos`. `buildUnsignedTxBody` takes the inner transactions and their UTxOs as two more arguments, and `balanceTxStep` what the rest of the bundle adds.
    * New errors: `GYBuildTxOnlyForOutermostTx`, for an inner transaction that carries others or has a condition on a balance before the bundle, `GYBuildTxTopLevelGuardConflict`, for one that asks for the same guard with two datums, and `GYBuildTxSubTxBalanceChanged` and `GYBuildTxSubTxUnknownInput`, for mappers of the extra configuration that would give value away.
* A transaction with scripts that is above the size or execution limits now fails with `GYBuildTxSizeTooBig` or `GYBuildTxExUnitsTooBig`, not with an error about its collateral. With random-improve coin selection, it is then built with fewer inputs if that is possible.
* UTxO-RPC: works on private networks (`GYPrivnet`), such as a local devnet of Dingo. The era history and the cost model for Plutus V3 come from the server there, and for `GYTestnetLegacy`. Mainnet, preprod and Preview keep the era histories that we know. `GYPrivnet` has to be set in code, a configuration file can not name it.
    * On Preview the provider starts now too, with the cost model for Plutus V3 of the server. If that is not the right one, as with older versions of Dolos (`txpipe/dolos#1329`), the network rejects transactions with Plutus V3 scripts.
    * A server that sends the length of slots in milliseconds can not have slots shorter than 0.1 seconds. 21 to 99 are refused, and up to 20 are taken as seconds.
    * An era history from the server with an era that is shorter than its slots is refused. Dingo 0.104.0 returns one after a hard fork, if an epoch before it had no block.
    * On all networks, the start of the network comes from `system_start` in the genesis, which can have a fraction of a second, and from `start_time` only if that is empty.
    * `utxoRpcGetParameters` and `convertPParams` take a `Maybe` for the values that we know. With `Nothing`, the ones of the server are used.
    * Transactions in the Dijkstra format can not be built with this provider yet, because UTxO-RPC does not have the new parameters.
* UTxO-RPC: waiting for a transaction works for every server. Before, a confirmed transaction could end in a `GrpcCancelled` error when the server had not closed the stream yet. The wait now takes `maxAttempts` times `checkInterval`, not the timeout of other calls, ends in a `GYAwaitTxException` like with the other providers, and goes on when the connection breaks or the server ends the stream early. It also finds a transaction that is on chain but not in the server's mempool, such as one that was submitted elsewhere.
* UTxO-RPC: the connection is opened again after the server shut down gracefully, such as Dolos when it is restarted. The first call may still fail. Needs `grapesy` 1.3, whose version of `http2` would otherwise keep the lost connection for good.
* UTxO-RPC: a call that exceeds its timeout always fails with `GrpcDeadlineExceeded`. Before, it could be `GrpcUnavailable`. Calls that fail at the same time open one new connection, not one each.
* UTxO-RPC: an output that has only the hash of its datum is returned as such. Before, it had an inline datum if the server knew the datum, and a transaction that spends it lacked the datum. This needs a server that sends the bytes of the output, like Dolos.
* UTxO-RPC: looking up the UTxOs of an address, payment credential or asset gets every page of the result. Before, it returned the first page only when the server split the result.
* UTxO-RPC: one UTxO with a Plutus V4 reference script, or with a simple script that asks for a guard, no longer fails the lookup for its whole address. The guard is read from the bytes of the output, because UTxO-RPC v1alpha has no field for it. Without these bytes, a guard that the server sends without a value is still an error. One that it leaves out of a list of scripts can not be noticed.
* Kupo: a reference script that can not be read is now an error. Before, its UTxO was returned without a script, and spending it cost too low a fee.
* Ogmios: proposals that change some protocol parameters or the cost models of some Plutus versions can be read. Before, one of them made the whole query fail.

## 0.14.1

* Added `utxosWithAsset` for efficiently querying of UTxOs containing a specified asset.

## 0.14.0

* Function to obtain `TxBodyContent BuildTx ApiEra` from `GYTxBody`, called `obtainTxBodyContentBuildTx` (also see `obtainTxBodyContentBuildTx'`). This is useful to build upon previously built transactions.
* Add support for treasury donation. See "Donation" test in `GeniusYield.Test.Privnet.Examples.Misc` module.
* Added extra build configuration (within `GYTxExtraConfiguration`) to provide for fee UTxO. If such a UTxO is provided then it's used to cover for transaction fees and we won't be exercising our usual logarithmic fee over approximation algorithm (see [specification](https://github.com/geniusyield/atlas/blob/main/src/GeniusYield/Transaction/CoinSelection/Specification.md) for details about this algorithm -- mainly the first few paras) since purpose of that algorithm is to select sufficient ADA from user's wallet to satisfy for fees but here we have separate fee UTxO which is expected to provide for it. `GYBuildTxFeeUtxoAdaInsufficient` error is returned if it proves to be insufficient (either fee is higher than ADA available in this UTxO or that subsequent change output lacks sufficient ADA to cover minimum ADA requirements of an output).

## 0.13.0

* Support of GHC 9.10 & 9.12.
* Updated to latest IOG libraries, in particular `cardano-api` version >= 10.13 & `cardano-node` version >= 10.3.
* Usage of reference scripts no longer prohibit PlutusV1 scripts which can now also be given via reference.
* On-chain code is now split into a separate package so that Atlas no longer depends upon `plutus-tx-plugin` which is constrained to a very specific GHC version. User's of Atlas, should have following `subdir` stanza when specifying Atlas dependency in their `cabal.project` file:
  ```
  subdir:
    plutus/atlas-onchain-common
    .
  ```
* Support of advanced transaction building configuration. Currently Atlas assumes that extra wallet inputs selected by coin selection algorithm are coming from key based wallet but these inputs could also come from script based wallet instead. Type `GYTxExtraConfiguration` has field `gytxecUtxoInputMapper` to allow for this configuration. Other fields included in `GYTxExtraConfiguration` provides advanced configuration, please see corresponding haddock for more details. Transaction building functions such as `buildTxBodyWithExtraConfiguration` allow passing this extra configuration.
* Support of extended verification keys. See `GYExtendedVerificationKey` type and related utilities such as `getExtendedVerificationKey`.
* Added `applyParam` to apply data encoded script parameter to a plutus script.
* Added `readScript'`, which is a variant of `readScript` where file contents are already loaded.

## 0.12.0

* `valueAdjust` now omits for entries if result of adjustment is zero.
* Port coin selection algorithm from [`cardano-wallet`](https://github.com/cardano-foundation/cardano-wallet) to Atlas. This is done in sync with our 3rd Milestone and allows us to support latest versions of node & other IOG tooling.
* Update to latest IOG dependencies.
* Support of monitoring mempool transactions (`mempoolTxs` query function).
* Support of government related queries such as `constitution` (to query the current constitution definition) and `proposals` (to fetch for proposals that are considered for ratification)
* Support of mempool based caching, enabled by setting `mempoolCache` in provider's configuration.
* Support of local transaction submission based caching (i.e., submitted transactions are considered to know for to be made available outputs & spent outputs), enabled by setting `localTxSubmissionCache` in provider's configuration.

## 0.11.1

* Adds support of Ogmios-Kupo provider, see section on providers at https://atlas-app.io/getting-started/endpoints.
* `ToJSON` instance for `GYTxOutRefCbor`.
* New `GeniusYield.Debug` module to perform Atlas's operation from repl.

## 0.11.0

* Allows reference scripts to be of version greater than the minimum supported constrained version of `GYTxSkeleton`. Thanks [@SeungheonOh](https://github.com/SeungheonOh) for finding [this bug](https://github.com/geniusyield/atlas/issues/404)! Please visit the linked issue for more details.

## 0.10.0

* Support of extended keys in `runGYTxMonadIO`.
* Don't throw error for querying DRep state in case of Maestro/BF provider.

## 0.9.0

* When spending an input, datum is now optional since it is not required to be specified in case it's inlined or not needed by associated Plutus script.

## 0.8.1

* Add combined stake address registration and delegation certificate.

## 0.8.0

* Note that there has been large internal refactoring inside this update, but these are mostly non breaking as we provide pattern & type synonyms to keep earlier behavior. In particular:
  * We define a new type `GYKeyHash kr` and all other key hashes such as `GYPaymentKeyHash`, `GYStakePoolId` are type synonyms around it.
  * We define a new type `GYCredential kr` and all other credentials such as `GYPaymentCredential` are type synonyms around it. 
  * Likewise types `GYSigningKey kr`, `GYVerificationKey kr`, `GYExtendedSigningKey kr` are newly introduced and previous relevant key types like `GYPaymentSigningKey` are simply type synonyms.
* Constructor of `GYPubKeyHash` is no longer exported.
* `readSomeSigningKey` is removed.
* Adds additional certificates such as those related to governance, drep participation, stake pool registration, etc.
* Tracks node version 10.1.3 and corresponding updated CLB version.
* Update default value of `GYAwaitTxParameters` to now have 100 max attempts.
* `GYInScript` and `GYStakeValScript` are now defined as a type synonyms around `GYBuildPlutusScript` whereas `GYMintScript` is a type synonym around `GYBuildScript` which now also includes simple scripts (besides plutus scripts). Pattern synonyms are provided for backwards compatibility. These and related functions such as `stakeValidatorVersionFromWitness`, `gyStakeValScriptToSerialisedScript` are now exported from `GeniusYield.Types.BuildScript` instead of `GeniusYield.Types.Script`.
* `GYTxWdrlWitness`, `GYTxCertWitness` are now defined as a type synonyms around generic `GYTxBuildWitness` and now also includes simple scripts. Pattern synonyms are provided to maintain backwards compatibility.
* Adds support for governance actions, namely proposal procedures & voting procedures.

## 0.7.0

* Era histories are now cached through entire run of the program whereas protocol parameters are fetched once per epoch. In case you were utilising era summary given by Atlas, note that era end of last era is now set to being unbounded.
* Bug fix for our caching mechanism, see PR [#370](https://github.com/geniusyield/atlas/pull/370) for more details.
* We no longer fetch registered stake pools as it is not required.
* Added utility functions to do slot to epoch related conversations.
* `addRefScript` now accepts for scripts that has version greater than or equal to `PlutusV2`.

## 0.6.3

* Avoid dependency upon `cardano-balance-tx:internal`. See [#368](https://github.com/geniusyield/atlas/issues/368) for more details.

## 0.6.2

* Give `Eq`, `Semigroup`, `Monoid` instance for `GYTxWitness`.
* Adds `valueAlter` utility function inside `GeniusYield.Types.Value` module.