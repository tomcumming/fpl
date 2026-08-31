module Fpl.Model.Result
  ( TeamSummary (..),
    TeamSummaries (..),
    gameSummary,
    Input (..),
    Prediction (..),
    model,
  )
where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Fpl.Types (Fixture (..), Result (..), Tallied (Goal), Tally, TeamCode)
import Statistics.Distribution.Poisson (PoissonDistribution, poisson)

data TeamSummary = TeamSummary
  { tsPlayed :: Int,
    tsScored :: Tally Goal,
    tsConceded :: Tally Goal
  }
  deriving (Show)

instance Semigroup TeamSummary where
  s1 <> s2 =
    TeamSummary
      { tsPlayed = tsPlayed s1 + tsPlayed s2,
        tsScored = tsScored s1 + tsScored s2,
        tsConceded = tsConceded s1 + tsConceded s2
      }

instance Monoid TeamSummary where
  mempty = TeamSummary 0 0 0

newtype TeamSummaries = TeamSummaries
  {unTeamSummaries :: M.Map TeamCode TeamSummary}
  deriving (Show)

instance Semigroup TeamSummaries where
  TeamSummaries ts1 <> TeamSummaries ts2 =
    M.unionWith (<>) ts1 ts2
      & TeamSummaries

instance Monoid TeamSummaries where
  mempty = TeamSummaries mempty

data GoalRatios = GoalRatios
  { grScored :: Double,
    grConceded :: Double
  }

tsRatios :: TeamSummary -> GoalRatios
tsRatios TeamSummary {..}
  | tsPlayed == 0 = GoalRatios 0 0
  | otherwise =
      GoalRatios
        { grScored = fromIntegral tsScored / fromIntegral tsPlayed,
          grConceded = fromIntegral tsConceded / fromIntegral tsPlayed
        }

gameSummary :: Fixture -> Result -> TeamSummaries
gameSummary Fixture {..} Result {..} =
  M.fromList
    [ (fixtHome, TeamSummary 1 resHome resAway),
      (fixtAway, TeamSummary 1 resAway resHome)
    ]
    & TeamSummaries

data Prediction = Prediction
  { predHome :: PoissonDistribution,
    predAway :: PoissonDistribution
  }
  deriving (Show)

data Input = Input
  { inpLastSeason :: Maybe TeamSummary,
    inpCurrentSeason :: TeamSummary
  }
  deriving (Show)

mkGoalRatios :: Input -> GoalRatios
mkGoalRatios Input {..} =
  GoalRatios
    { grScored = grScored lsr * lsw + grScored csr * (1 - lsw),
      grConceded = grConceded lsr * lsw + grConceded csr * (1 - lsw)
    }
  where
    lastSeason = fromMaybe promotedAverages inpLastSeason
    currentPlayed = tsPlayed inpCurrentSeason
    lsr = tsRatios lastSeason
    csr = tsRatios inpCurrentSeason
    lsw = lastSeasonWeight currentPlayed

-- | Rough average for promoted sides from last 3 years data.
promotedAverages :: TeamSummary
promotedAverages =
  TeamSummary
    { tsPlayed = 38,
      tsScored = 39,
      tsConceded = 77
    }

model :: Input -> Input -> Prediction
model inputHome inputAway =
  Prediction
    { predHome =
        grScored homeRatios + grConceded awayRatios
          & (/ 2)
          & clampRatio
          & adjustHome
          & poisson,
      predAway =
        grScored awayRatios + grConceded homeRatios
          & (/ 2)
          & clampRatio
          & adjustAway
          & poisson
    }
  where
    homeRatios = mkGoalRatios inputHome
    awayRatios = mkGoalRatios inputAway

-- | We clamp to roughly the highs and lows from the last 3 seasons
clampRatio :: Double -> Double
clampRatio = max (25 / 38) >>> min (100 / 38)

-- | Weight for last seasons results such that after f(0)=1 and f(5)~=0.2
lastSeasonWeight :: (Integral a) => a -> Double
lastSeasonWeight pldThisSeason = exp (((-1) / 3) * fromIntegral pldThisSeason)

-- | awayGoals / homeGoals
awayDisadvantage :: Double
awayDisadvantage = 0.9

adjustHome :: Double -> Double
adjustHome x = 2 * x / (1 + awayDisadvantage)

adjustAway :: Double -> Double
adjustAway x = 2 * awayDisadvantage * x / (1 + awayDisadvantage)
