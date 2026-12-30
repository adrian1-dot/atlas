module Main (main) where

import GeniusYield.OnChain.AStakeValidator.Compiled (writeAStakeValidator)
import GeniusYield.OnChain.BetRef.Compiled (writeBetRefValidator)
import GeniusYield.OnChain.BetRefV3.Compiled qualified as V3 (writeBetRefValidator)
import GeniusYield.OnChain.BetRefV4.Compiled qualified as V4 (writeBetRefValidator)
import GeniusYield.OnChain.Examples.ReadOracle.Compiled (writeReadOracleValidator)
import GeniusYield.OnChain.FakeCoin.Compiled (writeFakeCoin)
import GeniusYield.OnChain.GuardsV4.Compiled (writePaymentGuard, writePurposeScript)
import GeniusYield.OnChain.GuessRefInputDatum.Compiled (writeGuessRefInputDatumValidator)
import GeniusYield.OnChain.TestToken.Compiled (writeTestTokenPolicy)
import GeniusYield.OnChain.TestTokenV4.Compiled qualified as V4 (writeTestTokenPolicy)
import System.FilePath ((</>))

main :: IO ()
main =
  let getPath fn = "./../data" </> "compiled-scripts" </> fn <> ".bp"
   in do
        writeTestTokenPolicy $ getPath "test-token-policy"
        writeAStakeValidator $ getPath "a-stake-validator"
        writeFakeCoin $ getPath "fake-coin"
        writeReadOracleValidator $ getPath "read-oracle-validator"
        writeGuessRefInputDatumValidator $ getPath "guess-ref-input-datum-validator"
        writeBetRefValidator $ getPath "bet-ref-validator"
        V3.writeBetRefValidator $ getPath "bet-ref-validator-v3"
        V4.writeBetRefValidator $ getPath "bet-ref-validator-v4"
        writePurposeScript $ getPath "purpose-script-v4"
        writePaymentGuard $ getPath "payment-guard-v4"
        V4.writeTestTokenPolicy $ getPath "test-token-policy-v4"
