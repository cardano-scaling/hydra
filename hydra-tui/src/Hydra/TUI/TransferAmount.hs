-- | Exact positive ADA amounts, parsed against the selected output's balance.
module Hydra.TUI.TransferAmount (
  TransferAmount,
  parseAmount,
  fromLovelace,
  lovelace,
  renderAmount,
) where

import Data.Char (isDigit)
import Data.Text qualified as T
import Hydra.Prelude

newtype TransferAmount = TransferAmount Integer
  deriving stock (Eq, Show)

fromLovelace :: Integer -> Maybe TransferAmount
fromLovelace n = TransferAmount n <$ guard (n > 0)

lovelace :: TransferAmount -> Integer
lovelace (TransferAmount n) = n

parseAmount :: Integer -> Text -> Maybe TransferAmount
parseAmount limit text = do
  (whole, fraction) <- case T.splitOn "." (T.strip text) of
    [w] -> Just (w, "")
    [w, f] -> Just (w, f)
    [] -> Nothing
    _ : _ : _ : _ -> Nothing
  guard $ not (T.null whole && T.null fraction)
  guard $ T.all isDigit whole && T.all isDigit fraction
  let significantFraction = T.dropWhileEnd (== '0') fraction
  guard $ T.length significantFraction <= 6
  let amount = integer whole * 1000000 + integer significantFraction * 10 ^ (6 - T.length significantFraction)
  guard $ amount <= limit
  fromLovelace amount
 where
  integer = T.foldl' (\n c -> n * 10 + toInteger (ord c - ord '0')) 0

renderAmount :: TransferAmount -> Text
renderAmount (TransferAmount amount) =
  let (whole, fraction) = amount `divMod` 1000000
      fractionalDigits = T.dropWhileEnd (== '0') $ T.justifyRight 6 '0' $ show fraction
   in show whole <> if T.null fractionalDigits then "" else "." <> fractionalDigits
