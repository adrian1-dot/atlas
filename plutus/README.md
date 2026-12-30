# Atlas onchain

Hosts on-chain Plutus code referred by Atlas.

`cabal run atlas-onchain-compiler`, from this folder, writes all scripts to `../data/compiled-scripts`. Only commit those whose contract changed: a newer compiler gives the others another hash as well. The Plutus V2 scripts there are from an older compiler.

The version of Plutus Core is set in each `Compiled` module, because networks only accept what their protocol version knows: 1.0.0 for Plutus V2 and 1.1.0 for V3. V4 uses the default. `ScottEncoding` keeps V3 working before protocol version 11, where `case` on built-in values is not possible yet.
