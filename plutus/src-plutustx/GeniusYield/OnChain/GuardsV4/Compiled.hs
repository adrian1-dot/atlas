{-# OPTIONS_GHC -fplugin-opt Plinth.Plugin:target-version=1.2.0 #-}

module GeniusYield.OnChain.GuardsV4.Compiled (
  writePurposeScript,
  writePaymentGuard,
) where

import Data.ByteString.Short (fromShort)
import Data.Set qualified as Set
import Data.Text (Text)
import GeniusYield.OnChain.GuardsV4
import PlutusLedgerApi.Common (serialiseCompiledCode)
import PlutusTx qualified
import PlutusTx.Blueprint
import PlutusTx.Builtins.Internal (BuiltinUnit)

writePurposeScript :: FilePath -> IO ()
writePurposeScript fp = writeBlueprint fp $ blueprint "purpose-script" $$(PlutusTx.compile [||mkPurposeScript||])

writePaymentGuard :: FilePath -> IO ()
writePaymentGuard fp = writeBlueprint fp $ blueprint "payment-guard" $$(PlutusTx.compile [||mkPaymentGuard||])

blueprint :: Text -> PlutusTx.CompiledCode (PlutusTx.BuiltinData -> BuiltinUnit) -> ContractBlueprint
blueprint name code =
  MkContractBlueprint
    { contractId = Just name
    , contractPreamble =
        MkPreamble
          { preambleTitle = name
          , preambleDescription = Nothing
          , preambleVersion = "1.0.0"
          , preamblePlutusVersion = PlutusV4
          , preambleLicense = Nothing
          }
    , contractValidators =
        Set.singleton
          MkValidatorBlueprint
            { validatorTitle = name
            , validatorRedeemer =
                MkArgumentBlueprint
                  { argumentTitle = Nothing
                  , argumentSchema = definitionRef @PlutusTx.BuiltinData
                  , -- The blueprint library has no purpose for a guard, but it wants one.
                    argumentPurpose = Set.singleton Spend
                  , argumentDescription = Nothing
                  }
            , validatorParameters = []
            , validatorDescription = Nothing
            , validatorDatum = Nothing
            , validatorCompiled = Just $ compiledValidator PlutusV4 $ fromShort $ serialiseCompiledCode code
            }
    , contractDefinitions = deriveDefinitions @'[PlutusTx.BuiltinData]
    }
