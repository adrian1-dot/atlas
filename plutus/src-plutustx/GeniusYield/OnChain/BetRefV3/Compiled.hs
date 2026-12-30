{-# OPTIONS_GHC -fplugin-opt Plinth.Plugin:datatypes=ScottEncoding #-}
{-# OPTIONS_GHC -fplugin-opt Plinth.Plugin:target-version=1.1.0 #-}

module GeniusYield.OnChain.BetRefV3.Compiled (
  betRefValidator,
  writeBetRefValidator,
) where

import Data.ByteString (ByteString)
import Data.ByteString.Short (fromShort)
import Data.Function ((&))
import Data.Set qualified as Set
import GeniusYield.OnChain.BetRef.Types
import GeniusYield.OnChain.BetRefV3
import PlutusLedgerApi.Common (serialiseCompiledCode)
import PlutusTx qualified
import PlutusTx.Blueprint
import PlutusTx.Builtins.Internal (BuiltinUnit)

betRefValidatorBP :: ContractBlueprint
betRefValidatorBP =
  MkContractBlueprint
    { contractId = Just "bet-ref-v3"
    , contractPreamble =
        MkPreamble
          { preambleTitle = "bet-ref-v3"
          , preambleDescription = Nothing
          , preambleVersion = "1.0.0"
          , preamblePlutusVersion = PlutusV3
          , preambleLicense = Nothing
          }
    , contractValidators =
        Set.singleton
          MkValidatorBlueprint
            { validatorTitle = "bet-ref-v3"
            , validatorRedeemer =
                MkArgumentBlueprint
                  { argumentTitle = Nothing
                  , argumentSchema = definitionRef @BetRefAction
                  , argumentPurpose = commonPurp
                  , argumentDescription = Nothing
                  }
            , validatorParameters =
                [ MkParameterBlueprint
                    { parameterTitle = Just "BetRefParams"
                    , parameterSchema = definitionRef @BetRefParams
                    , parameterPurpose = commonPurp
                    , parameterDescription = Nothing
                    }
                ]
            , validatorDescription = Nothing
            , validatorDatum =
                Just $
                  MkArgumentBlueprint
                    { argumentTitle = Nothing
                    , argumentSchema = definitionRef @BetRefDatum
                    , argumentPurpose = commonPurp
                    , argumentDescription = Nothing
                    }
            , validatorCompiled = Just $ compiledValidator PlutusV3 betRefValidatorScript
            }
    , contractDefinitions = deriveDefinitions @'[BetRefParams, BetRefDatum, BetRefAction]
    }
 where
  commonPurp = Set.singleton Spend

writeBetRefValidator :: FilePath -> IO ()
writeBetRefValidator fp = writeBlueprint fp betRefValidatorBP

betRefValidatorScript :: ByteString
betRefValidatorScript = serialiseCompiledCode betRefValidator & fromShort

betRefValidator :: PlutusTx.CompiledCode (PlutusTx.BuiltinData -> PlutusTx.BuiltinData -> BuiltinUnit)
betRefValidator = $$(PlutusTx.compile [||mkBetRefValidator||])
