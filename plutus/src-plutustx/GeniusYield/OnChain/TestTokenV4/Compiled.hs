{-# OPTIONS_GHC -fplugin-opt Plinth.Plugin:target-version=1.2.0 #-}

module GeniusYield.OnChain.TestTokenV4.Compiled (
  originalParameterisedTestTokenPolicy,
  originalParameterisedTestTokenPolicyScript,
  writeTestTokenPolicy,
) where

import Data.ByteString (ByteString)
import Data.ByteString.Short (fromShort)
import Data.Function ((&))
import Data.Set qualified as Set
import GeniusYield.OnChain.TestTokenV4
import PlutusLedgerApi.Common (serialiseCompiledCode)
import PlutusLedgerApi.V4 qualified
import PlutusTx qualified
import PlutusTx.Blueprint
import PlutusTx.Builtins.Internal (BuiltinUnit)

testTokenPolicyBP :: ContractBlueprint
testTokenPolicyBP =
  MkContractBlueprint
    { contractId = Just "test-token-policy-v4"
    , contractPreamble =
        MkPreamble
          { preambleTitle = "Test Token Policy"
          , preambleDescription = Nothing
          , preambleVersion = "1.0.0"
          , preamblePlutusVersion = PlutusV4
          , preambleLicense = Nothing
          }
    , contractValidators =
        Set.singleton
          MkValidatorBlueprint
            { validatorTitle = "Test token policy"
            , validatorRedeemer =
                MkArgumentBlueprint
                  { argumentTitle = Nothing
                  , argumentSchema = definitionRef @Integer
                  , argumentPurpose = Set.fromList [Mint]
                  , argumentDescription = Nothing
                  }
            , validatorParameters =
                [ MkParameterBlueprint
                    { parameterTitle = Just "count"
                    , parameterSchema = definitionRef @Integer
                    , parameterPurpose = Set.singleton Mint
                    , parameterDescription = Nothing
                    }
                , MkParameterBlueprint
                    { parameterTitle = Just "token-name"
                    , parameterSchema = definitionRef @PlutusLedgerApi.V4.TokenName
                    , parameterPurpose = Set.singleton Mint
                    , parameterDescription = Nothing
                    }
                , MkParameterBlueprint
                    { parameterTitle = Just "outref"
                    , parameterSchema = definitionRef @PlutusLedgerApi.V4.TxOutRef
                    , parameterPurpose = Set.singleton Mint
                    , parameterDescription = Nothing
                    }
                ]
            , validatorDescription = Nothing
            , validatorDatum = Nothing
            , validatorCompiled = Just $ compiledValidator PlutusV4 originalParameterisedTestTokenPolicyScript
            }
    , contractDefinitions = deriveDefinitions @'[Integer, PlutusLedgerApi.V4.TokenName, PlutusLedgerApi.V4.TxOutRef]
    }

writeTestTokenPolicy :: FilePath -> IO ()
writeTestTokenPolicy fp = writeBlueprint fp testTokenPolicyBP

originalParameterisedTestTokenPolicyScript :: ByteString
originalParameterisedTestTokenPolicyScript = serialiseCompiledCode originalParameterisedTestTokenPolicy & fromShort

originalParameterisedTestTokenPolicy :: PlutusTx.CompiledCode (PlutusTx.BuiltinData -> PlutusTx.BuiltinData -> PlutusTx.BuiltinData -> PlutusTx.BuiltinData -> BuiltinUnit)
originalParameterisedTestTokenPolicy = $$(PlutusTx.compile [||mkTestTokenPolicy||])
