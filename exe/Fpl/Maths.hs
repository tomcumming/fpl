module Fpl.Maths
  ( weightedMean,
    Poisson (..),
    scalePoisson,
    poissonProbs,
  )
where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Monoid (Sum (..))
import Statistics.Distribution qualified as Stats
import Statistics.Distribution.Poisson qualified as Stats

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

newtype Poisson x = Poisson {poissonLambda :: Double}
  deriving (Eq, Ord, Show)

scalePoisson :: (Real a) => a -> Poisson x -> Poisson x
scalePoisson k (Poisson l) = realToFrac k * l & Poisson

poissonProbs :: (Enum a) => Poisson a -> [(a, Double)]
poissonProbs (Poisson l) = do
  k <- [0 :: Int ..]
  pure (toEnum k, Stats.probability (Stats.poisson l) k)
