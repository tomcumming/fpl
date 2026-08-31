module Fpl.Model.Result.Evaluate
  ( mkTestingData,
    likelihoods,
  )
where

import Data.Bitraversable (secondA)
import Data.Foldable (toList)
import Data.Function ((&))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Sequence qualified as Seq
import Data.Traversable (mapAccumL)
import Fpl.Model.Result
  ( Input (..),
    Prediction (..),
    gameSummary,
    model,
    unTeamSummaries,
  )
import Fpl.Types (Fixture (..), Result (..))
import Statistics.Distribution (probability)

mkTestingData ::
  (Foldable t) =>
  t (Fixture, Maybe Result) ->
  [((Fixture, Result), (Input, Input))]
mkTestingData allFixtures = do
  let seasons =
        allFixtures
          & toList
          & mapMaybe (secondA id)
          & fmap (\(f, r) -> M.singleton (fixtSeason f) (Seq.singleton (f, r)))
          & M.unionsWith (<>)

  let seasonSummaries =
        seasons
          & fmap (foldMap (uncurry gameSummary))

  do
    (year, frs) <- M.toAscList seasons
    lastYearSummary <- seasonSummaries M.!? pred year & maybeToList
    ((f, r), runnings) <-
      frs
        & mapAccumL
          (\s (f, r) -> (gameSummary f r <> s, ((f, r), s)))
          mempty
        & snd
        & toList
    let inputHome =
          Input
            { inpLastSeason = unTeamSummaries lastYearSummary M.!? fixtHome f,
              inpCurrentSeason =
                unTeamSummaries runnings M.!? fixtHome f
                  & fromMaybe mempty
            }
    let inputAway =
          Input
            { inpLastSeason = unTeamSummaries lastYearSummary M.!? fixtAway f,
              inpCurrentSeason =
                unTeamSummaries runnings M.!? fixtAway f
                  & fromMaybe mempty
            }
    pure ((f, r), (inputHome, inputAway))

-- | Likelihood of seeing actual home and away goals based on model
likelihoods :: (Result, (Input, Input)) -> (Double, Double)
likelihoods (r, (ih, ia)) =
  ( probability predHome (resHome r & fromIntegral),
    probability predAway (resAway r & fromIntegral)
  )
  where
    Prediction {..} = model ih ia
