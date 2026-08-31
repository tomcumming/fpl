module Fpl.Model.Points
  ( PointsBreakdown (..),
    predictPointsPerMin,
    blendSeasons,
  )
where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Functor.Apply (Apply, liftF2)
import Data.Monoid (Sum (..))
import Data.Pointed (Pointed, point)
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
  deriving (Functor, Foldable, Traversable, Show)

instance Pointed PointsBreakdown where
  point x = PointsBreakdown x x x x x x x x x x

instance Apply PointsBreakdown where
  liftF2 f pb1 pb2 =
    PointsBreakdown
      { pbConceded = f (pbConceded pb1) (pbConceded pb2),
        pbScored = f (pbScored pb1) (pbScored pb2),
        pbAssists = f (pbAssists pb1) (pbAssists pb2),
        pbDefCon = f (pbDefCon pb1) (pbDefCon pb2),
        pbYellows = f (pbYellows pb1) (pbYellows pb2),
        pbReds = f (pbReds pb1) (pbReds pb2),
        pbOwnGoals = f (pbOwnGoals pb1) (pbOwnGoals pb2),
        pbPenMiss = f (pbPenMiss pb1) (pbPenMiss pb2),
        pbSaves = f (pbSaves pb1) (pbSaves pb2),
        pbPenSaves = f (pbPenSaves pb1) (pbPenSaves pb2)
      }

-- TODO this should probably scale points per goal, conceded etc based on
-- change of position?

-- | Provides a weighted mean.
blendSeasons ::
  (Foldable t, Fractional a, Ord a) =>
  t (a, PointsBreakdown a) ->
  Maybe (PointsBreakdown a)
blendSeasons inpts
  | totalWeight > 0 = pbSum <&> (/ totalWeight) & Just
  | otherwise = Nothing
  where
    totalWeight = foldMap (fst >>> Sum) inpts & getSum
    pbSum =
      foldr
        (\(w, pbc) pbp -> liftF2 (+) (pbc <&> (* w)) pbp)
        (point 0)
        inpts

predictPointsPerMin ::
  (Double, Double) ->
  (Double, Double) ->
  PlayerSummary ->
  PointsBreakdown Double
predictPointsPerMin teamScored teamConceded ps
  | psMins ps <= 0 = error "predictPointsPerMin 0 mins!"
  | otherwise =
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

checkPoisson msg n
  | n < 0 = error $ show n <> msg
  | isNaN n = error $ show n <> msg
  | otherwise = n

clipGoalRate :: Double -> Double
clipGoalRate = max (27 / 38) >>> min (100 / 38)

-- | Includes clean sheet bonus
predictConcededPoints :: (Double, Double) -> PlayerSummary -> Double
predictConcededPoints (expTeamConceded, _avgTeamConceded) PlayerSummary {..} =
  sum expectedPoints / 90
  where
    p = clipGoalRate expTeamConceded & checkPoisson "expTC" & Stats.poisson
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
    scoreMult = clipGoalRate expTeamScored / clipGoalRate avgTeamScored

predictAssistPoints ::
  (Double, Double) ->
  PlayerSummary ->
  Double
predictAssistPoints (expTeamScored, avgTeamScored) PlayerSummary {..} =
  perMin psAssists psMins * scoreMult * realToFrac (assistPoints 1)
  where
    scoreMult = clipGoalRate expTeamScored / clipGoalRate avgTeamScored

predictDefConPoints :: PlayerSummary -> Double
predictDefConPoints PlayerSummary {..} = case defConRequired psPos of
  Nothing -> 0
  Just req ->
    let prob = Stats.complCumulative (Stats.poisson $ checkPoisson "dc" dcPer90) (realToFrac req)
     in (prob * realToFrac defConPoints) / 90
  where
    dcPer90 = realToFrac psDefCons * 90 / realToFrac psMins

predictSavePoints :: PlayerSummary -> Double
predictSavePoints PlayerSummary {..}
  | isNaN savesPer90 = error $ show PlayerSummary {..}
  | savesPer90 < 0 = error $ show PlayerSummary {..}
  | otherwise =
      [ prob * realToFrac threeShotsSavedPoints
      | n <- [1.5],
        let prob = Stats.complCumulative (dist ()) (n * 3)
      ]
        & sum
        & (/ 90)
  where
    savesPer90 = 90 * realToFrac psSaved / realToFrac psMins
    dist () = Stats.poisson $ checkPoisson "saves" savesPer90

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
