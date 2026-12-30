# Atlas onchain

Hosts on-chain Plutus code referred by Atlas.

To change a contract:

1. Change its module in `src-plutustx`. A new one also needs a `Compiled` module, both of them in `atlas-onchain.cabal`, and a line in `app-plutustx/Main.hs`.
2. Run `cabal run atlas-onchain-compiler` from this folder. It writes all scripts to `../data/compiled-scripts`.
3. Only commit the scripts whose contract changed, and restore the others: a newer compiler gives them another hash as well. The Plutus V2 scripts there are from an older compiler.
4. Rebuild the tests that use the script. They embed it when they are compiled, and cabal does not notice that it changed, so touch the module that embeds it: `grep -rn compiled-scripts ../tests* ../src*` finds it.

The version of Plutus Core is set in each `Compiled` module, because networks only accept what their protocol version knows: 1.0.0 for Plutus V2, 1.1.0 for V3 and 1.2.0 for V4. `ScottEncoding` keeps V3 working before protocol version 11, where `case` on built-in values is not possible yet.
