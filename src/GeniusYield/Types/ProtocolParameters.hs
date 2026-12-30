module GeniusYield.Types.ProtocolParameters (
  ApiProtocolParameters (..),
  conwayProtocolParameters,
  protocolParametersInEra,
) where

import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Era (LedgerEra)
import Cardano.Ledger.Core qualified as Ledger (PParams, downgradePParams)

-- | Protocol parameters of the era that the ledger is in.
data ApiProtocolParameters
  = ConwayProtocolParameters !(Ledger.PParams (LedgerEra Exp.ConwayEra))
  | DijkstraProtocolParameters !(Ledger.PParams (LedgerEra Exp.DijkstraEra))
  deriving stock (Eq, Show)

-- | The parameters for a transaction in the Conway format. Those that only the Dijkstra era has are left out.
conwayProtocolParameters :: ApiProtocolParameters -> Ledger.PParams (LedgerEra Exp.ConwayEra)
conwayProtocolParameters = \case
  ConwayProtocolParameters pp -> pp
  DijkstraProtocolParameters pp -> Ledger.downgradePParams () pp

-- | The parameters for a transaction in the format of the given era. 'Nothing' for a Dijkstra transaction, if we only know the Conway parameters.
protocolParametersInEra :: Exp.Era era -> ApiProtocolParameters -> Maybe (Ledger.PParams (LedgerEra era))
protocolParametersInEra era pp = case era of
  Exp.ConwayEra -> Just $ conwayProtocolParameters pp
  Exp.DijkstraEra -> case pp of
    ConwayProtocolParameters _ -> Nothing
    DijkstraProtocolParameters pp' -> Just pp'
