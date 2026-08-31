module Fpl.Model.Points
  ( PointsBreakdown (..),
    predictPointsPerMin,
  )
where

import Data.Function ((&))
import Fpl.Data.Bootstrap (PlayerSummary (..))
import Fpl.Rules.Scoring
  ( assistPoints,
    defConPoints,
    defConRequired,
    goalPoints,
    goalsConcPoints,
    ownGoalPoints,
    penMissPoints,
    penSavePoints,
    redCardPoints,
    threeShotsSavedPoints,
    yellowCardPoints,
  )
import Fpl.Types (Minutes, Tallied (..), Tally)
import Statistics.Distribution qualified as Stats
import Statistics.Distribution.Poisson qualified as Stats

perMin :: Tally t -> Minutes -> Double
perMin a m = realToFrac a / realToFrac m

data PointsBreakdown a = PointsBreakdown
  { pbConceded :: a,
    pbScored :: a,
    pbAssists :: a,
    pbDefCon :: a,
    pbYellows :: a,
    pbReds :: a,
    pbOwnGoals :: a,
    pbPenMiss :: a,
    pbSaves :: a,
    pbPenSaves :: a
  }
  deriving (Functor, Foldable, Show)

predictPointsPerMin ::
  (Double, Double) ->
  (Double, Double) ->
  PlayerSummary ->
  PointsBreakdown Double
predictPointsPerMin teamScored teamConceded ps =
  PointsBreakdown
    { pbConceded = predictConcededPoints teamConceded ps,
      pbScored = predictGoalPoints teamScored ps,
      pbAssists = predictAssistPoints teamScored ps,
      pbDefCon = predictDefConPoints ps,
      pbYellows = predictSimple yellowCardPoints psYellows ps,
      pbReds = predictSimple redCardPoints psReds ps,
      pbOwnGoals = predictSimple ownGoalPoints psOwnGoals ps,
      pbPenMiss = predictSimple penMissPoints psPenMiss ps,
      pbSaves = predictSavePoints ps,
      pbPenSaves = predictSimple penSavePoints psPenSave ps
    }

-- | Includes clean sheet bonus
predictConcededPoints :: (Double, Double) -> PlayerSummary -> Double
predictConcededPoints (expTeamConceded, _avgTeamConceded) PlayerSummary {..} =
  sum expectedPoints / 90
  where
    p = Stats.poisson expTeamConceded
    expectedPoints =
      [ realToFrac (goalsConcPoints psPos g) * Stats.probability p (fromEnum g)
      | g <- [0 .. 9]
      ]

predictGoalPoints ::
  (Double, Double) ->
  PlayerSummary ->
  Double
predictGoalPoints (expTeamScored, avgTeamScored) PlayerSummary {..} =
  perMin psScored psMins * scoreMult * realToFrac (goalPoints psPos 1)
  where
    scoreMult = expTeamScored / avgTeamScored

predictAssistPoints ::
  (Double, Double) ->
  PlayerSummary ->
  Double
predictAssistPoints (expTeamScored, avgTeamScored) PlayerSummary {..} =
  perMin psAssists psMins * scoreMult * realToFrac (assistPoints 1)
  where
    scoreMult = expTeamScored / avgTeamScored

predictDefConPoints :: PlayerSummary -> Double
predictDefConPoints PlayerSummary {..} = case defConRequired psPos of
  Nothing -> 0
  Just req ->
    let prob = Stats.complCumulative (Stats.poisson dcPer90) (realToFrac req)
     in (prob * realToFrac defConPoints) / 90
  where
    dcPer90 = realToFrac psDefCons * 90 / realToFrac psMins

predictSavePoints :: PlayerSummary -> Double
predictSavePoints PlayerSummary {..} =
  [ prob * realToFrac threeShotsSavedPoints
  | n <- [1.5],
    let prob = Stats.complCumulative dist (n * 3)
  ]
    & sum
    & (/ 90)
  where
    savesPer90 = 90 * realToFrac psSaved / realToFrac psMins
    dist = Stats.poisson savesPer90

predictSimple ::
  (Real a) =>
  Tally Point ->
  (PlayerSummary -> a) ->
  PlayerSummary ->
  Double
predictSimple pts f ps =
  realToFrac pts
    * realToFrac (f ps)
    / realToFrac (psMins ps)
