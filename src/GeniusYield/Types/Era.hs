{- |
Module      : GeniusYield.Types.Era
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Types.Era (
  GYEra (..),
  ApiEra,
  apiSBE,
) where

import Cardano.Api qualified as Api.S

-- | The eras that we support.
data GYEra = GYConway | GYDijkstra
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- TODO: Make this module internal.
type ApiEra = Api.S.ConwayEra
apiSBE :: Api.S.ShelleyBasedEra Api.S.ConwayEra
apiSBE = Api.S.ShelleyBasedEraConway
