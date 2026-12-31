module Fpl.Model.Result
  ( Poisson (..),
    TeamSummary (..),
    TeamSummaries (..),
    gameSummary,
    Prediction (..),
    model,
    promotedAverages,
  )
where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Map.Strict qualified as M
import Fpl.Types (Fixture (..), Result (..), Tallied (Goal), Tally, TeamCode)

newtype Poisson = Poisson {poissonLambda :: Double}
  deriving newtype (Eq, Ord, Show)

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

gameSummary :: Fixture -> Result -> TeamSummaries
gameSummary Fixture {..} Result {..} =
  M.fromList
    [ (fixtHome, TeamSummary 1 resHome resAway),
      (fixtAway, TeamSummary 1 resAway resHome)
    ]
    & TeamSummaries

data Prediction = Prediction
  { predHome :: Poisson,
    predAway :: Poisson
  }
  deriving (Show)

-- | Rough average for promoted sides from last 3 years data.
promotedAverages :: TeamSummary
promotedAverages =
  TeamSummary
    { tsPlayed = 38,
      tsScored = 39,
      tsConceded = 77
    }

model :: TeamSummary -> TeamSummary -> Prediction
model inputHome inputAway =
  Prediction
    { predHome =
        scoredRatio inputHome + concededRatio inputAway
          & (/ 2)
          & clampRatio
          & adjustHome
          & Poisson,
      predAway =
        scoredRatio inputAway + concededRatio inputHome
          & (/ 2)
          & clampRatio
          & adjustAway
          & Poisson
    }

scoredRatio :: TeamSummary -> Double
scoredRatio TeamSummary {tsScored, tsPlayed} =
  realToFrac tsScored
    / realToFrac tsPlayed

concededRatio :: TeamSummary -> Double
concededRatio TeamSummary {tsConceded, tsPlayed} =
  realToFrac tsConceded
    / realToFrac tsPlayed

-- | We clamp to roughly the highs and lows from the last 3 seasons
clampRatio :: Double -> Double
clampRatio = max (25 / 38) >>> min (100 / 38)

-- | awayGoals / homeGoals
awayDisadvantage :: Double
awayDisadvantage = 0.9

adjustHome :: Double -> Double
adjustHome x = 2 * x / (1 + awayDisadvantage)

adjustAway :: Double -> Double
adjustAway x = 2 * awayDisadvantage * x / (1 + awayDisadvantage)
