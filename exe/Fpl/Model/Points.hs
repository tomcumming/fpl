module Fpl.Model.Points
  ( AttackMult (..),
    PointsBreakdown (..),
    -- predictPointsPerMin,
    predictPoints,
    blendSeasons,
  )
where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Functor.Apply (Apply, liftF2)
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))
import Data.Pointed (Pointed, point)
import Data.Tuple qualified as Tuple
import Fpl.Data.Bootstrap (PlayerSummary (..))
import Fpl.Maths (Poisson (Poisson), poissonProbs, scalePoisson, weightedMean)
import Fpl.Rules.Scoring
  ( assistPoints,
    defConPoints,
    defConRequired,
    goalPoints,
    goalsConcPoints,
    minutesPoints,
    ownGoalPoints,
    penMissPoints,
    penSavePoints,
    redCardPoints,
    threeShotsSavedPoints,
    yellowCardPoints,
  )
import Fpl.Types (Expected, Minutes, Tallied (..), Tally)
import Statistics.Distribution qualified as Stats
import Statistics.Distribution.Poisson qualified as Stats

newtype AttackMult = AttackMult {getAttackMult :: Double}
  deriving newtype (Eq, Ord, Num, Real, Show)

data PointsBreakdown a = PointsBreakdown
  { pbAppearance :: a,
    pbConceded :: a,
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
  point x = PointsBreakdown x x x x x x x x x x x

instance Apply PointsBreakdown where
  liftF2 f pb1 pb2 =
    PointsBreakdown
      { pbAppearance = f (pbAppearance pb1) (pbAppearance pb2),
        pbConceded = f (pbConceded pb1) (pbConceded pb2),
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

predictPoints ::
  AttackMult ->
  Poisson (Tally Goal) ->
  Minutes ->
  PlayerSummary ->
  PointsBreakdown (Expected Point)
predictPoints attackMult expConcede mins ps =
  PointsBreakdown
    { pbAppearance = minutesPoints mins & realToFrac,
      pbConceded = predictConcededPoints expConcede mins ps,
      pbScored = predictGoalPoints attackMult mins ps,
      pbAssists = predictAssistPoints attackMult mins ps,
      pbDefCon = predictDefConPoints mins ps,
      pbYellows = predictSimple yellowCardPoints psYellows mins ps,
      pbReds = predictSimple redCardPoints psReds mins ps,
      pbOwnGoals = predictSimple ownGoalPoints psOwnGoals mins ps,
      pbPenMiss = predictSimple penMissPoints psPenMiss mins ps,
      pbSaves = predictSavePoints mins ps,
      pbPenSaves = predictSimple penSavePoints psPenSave mins ps
    }

predictConcededPoints ::
  Poisson (Tally Goal) ->
  Minutes ->
  PlayerSummary ->
  Expected Point
predictConcededPoints conceded mins PlayerSummary {psPos} =
  (poissonProbs adjRate & take 10)
    <&> (Tuple.swap >>> fmap (goalsConcPoints psPos mins >>> realToFrac))
    & weightedMean
    & fromMaybe 0
  where
    adjRate = scalePoisson (mins / 90) conceded

predictGoalPoints ::
  AttackMult ->
  Minutes ->
  PlayerSummary ->
  Expected Point
predictGoalPoints attackMult mins PlayerSummary {psPos, psScored, psMins}
  | psMins <= 0 = 0
  | otherwise =
      (poissonProbs rate & take 10)
        <&> (Tuple.swap >>> fmap (goalPoints psPos >>> realToFrac))
        & weightedMean
        & fromMaybe 0
  where
    rate = realToFrac mins * goalsPerMin & realToFrac & Poisson @(Tally Goal)
    goalsPerMin :: Expected Goal =
      realToFrac attackMult
        * realToFrac psScored
        / realToFrac psMins

predictAssistPoints ::
  AttackMult ->
  Minutes ->
  PlayerSummary ->
  Expected Point
predictAssistPoints attackMult mins PlayerSummary {psAssists, psMins}
  | psMins <= 0 = 0
  | otherwise =
      (poissonProbs rate & take 10)
        <&> (Tuple.swap >>> fmap (assistPoints >>> realToFrac))
        & weightedMean
        & fromMaybe 0
  where
    rate =
      realToFrac mins * assistsPerMin
        & realToFrac
        & Poisson @(Tally Assist)
    assistsPerMin :: Expected Assist =
      realToFrac attackMult
        * realToFrac psAssists
        / realToFrac psMins

predictDefConPoints ::
  Minutes ->
  PlayerSummary ->
  Expected Point
predictDefConPoints mins PlayerSummary {psDefCons, psMins, psPos}
  | psMins > 0,
    Just req <- defConRequired psPos =
      Stats.complCumulative
        rate
        (realToFrac req - 1)
        & realToFrac
        & (* realToFrac defConPoints)
  | otherwise = 0
  where
    defConsPerMin :: Expected DefCon = realToFrac psDefCons / realToFrac psMins
    rate = realToFrac mins * defConsPerMin & realToFrac & Stats.poisson

predictSimple ::
  Tally Point ->
  (PlayerSummary -> Tally a) ->
  Minutes ->
  PlayerSummary ->
  Expected Point
predictSimple pts tally mins ps
  | psMins ps <= 0 = 0
  | otherwise = rate * realToFrac mins * realToFrac pts
  where
    rate = realToFrac (tally ps) / realToFrac (psMins ps)

predictSavePoints ::
  Minutes ->
  PlayerSummary ->
  Expected Point
predictSavePoints mins PlayerSummary {psMins, psSaved}
  | psMins <= 0 = 0
  | otherwise =
      [1 .. 10]
        <&> ((* 3) >>> addSavePoints)
        & sum
  where
    rate =
      realToFrac mins * realToFrac psSaved / realToFrac psMins
        & Stats.poisson
    addSavePoints saves =
      Stats.complCumulative rate (saves - 1)
        & realToFrac
        & (* realToFrac threeShotsSavedPoints)
