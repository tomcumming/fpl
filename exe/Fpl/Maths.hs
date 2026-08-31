module Fpl.Maths
  ( weightedMean,
  )
where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Monoid (Sum (..))

weightedMean ::
  (Foldable t) =>
  (RealFloat b) =>
  t (Double, b) -> Maybe b
weightedMean ps
  | isInfinite result = Nothing
  | isNaN result = Nothing
  | otherwise = Just result
  where
    result = weightedSum / realToFrac totalWeight
    weightedSum =
      foldMap (\(w, x) -> realToFrac w * x & Sum) ps
        & getSum
    totalWeight = foldMap (fst >>> Sum) ps & getSum
