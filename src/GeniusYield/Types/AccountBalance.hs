{- |
Module      : GeniusYield.Types.AccountBalance
Copyright   : (c) 2023 GYELD GMBH
License     : Apache 2.0
Maintainer  : support@geniusyield.co
Stability   : develop
-}
module GeniusYield.Types.AccountBalance (
  GYAccountBalanceRange (..),
  accountBalanceAtLeast,
  accountBalanceBelow,
  accountBalanceExactly,
  accountBalanceRangeToLedger,
  accountBalanceRangeFromLedger,
) where

import Cardano.Ledger.Api qualified as Ledger
import Cardano.Ledger.BaseTypes qualified as Ledger (Exclusive (..), Inclusive (..))
import Cardano.Ledger.Coin qualified as Ledger
import Control.Applicative ((<|>))
import GeniusYield.Imports

-- | The lovelace that a stake address (account) must hold. Combining two ranges gives what both allow.
data GYAccountBalanceRange = GYAccountBalanceRange
  { gyabAtLeast :: !(Maybe Natural)
  , gyabBelow :: !(Maybe Natural)
  }
  deriving stock (Eq, Ord, Show)

instance Semigroup GYAccountBalanceRange where
  GYAccountBalanceRange l1 u1 <> GYAccountBalanceRange l2 u2 = GYAccountBalanceRange (both max l1 l2) (both min u1 u2)
   where
    both f (Just a) (Just b) = Just $ f a b
    both _ a b = a <|> b

accountBalanceAtLeast :: Natural -> GYAccountBalanceRange
accountBalanceAtLeast n = GYAccountBalanceRange (Just n) Nothing

accountBalanceBelow :: Natural -> GYAccountBalanceRange
accountBalanceBelow n = GYAccountBalanceRange Nothing (Just n)

accountBalanceExactly :: Natural -> GYAccountBalanceRange
accountBalanceExactly n = GYAccountBalanceRange (Just n) (Just $ n + 1)

-- | A range without bounds becomes "at least 0", so the ledger still checks that the stake address is registered.
accountBalanceRangeToLedger :: GYAccountBalanceRange -> Ledger.AccountBalanceInterval era
accountBalanceRangeToLedger = \case
  GYAccountBalanceRange Nothing Nothing -> Ledger.AccountBalanceLowerBound (Ledger.Inclusive $ coin 0)
  GYAccountBalanceRange (Just l) Nothing -> Ledger.AccountBalanceLowerBound (Ledger.Inclusive $ coin l)
  GYAccountBalanceRange Nothing (Just u) -> Ledger.AccountBalanceUpperBound (Ledger.Exclusive $ coin u)
  GYAccountBalanceRange (Just l) (Just u)
    | u == l + 1 -> Ledger.AccountBalanceExact $ coin l
    | otherwise -> Ledger.AccountBalanceBothBounds (Ledger.Inclusive $ coin l) (Ledger.Exclusive $ coin u)
 where
  coin = Ledger.Coin . toInteger

accountBalanceRangeFromLedger :: Ledger.AccountBalanceInterval era -> GYAccountBalanceRange
accountBalanceRangeFromLedger = \case
  Ledger.AccountBalanceLowerBound (Ledger.Inclusive l) -> accountBalanceAtLeast $ natural l
  Ledger.AccountBalanceUpperBound (Ledger.Exclusive u) -> accountBalanceBelow $ natural u
  Ledger.AccountBalanceBothBounds (Ledger.Inclusive l) (Ledger.Exclusive u) -> GYAccountBalanceRange (Just $ natural l) (Just $ natural u)
  Ledger.AccountBalanceExact c -> accountBalanceExactly $ natural c
 where
  natural = fromInteger . Ledger.unCoin
