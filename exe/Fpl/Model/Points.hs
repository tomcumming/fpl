module Fpl.Model.Points
  ( PointsBreakdown (..),
    -- predictPointsPerMin,
    predictPoints,
    blendSeasons,
  )
where

import Control.Category ((>>>))
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Functor.Apply (Apply, liftF2)
import Data.Monoid (Sum (..))
import Data.Pointed (Pointed, point)
import Data.Random (RVar)
import Data.Random.Distribution.Binomial (binomial)
import Data.Random.Distribution.Poisson (poisson)
import Fpl.Data.Bootstrap (PlayerSummary (..))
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
import Fpl.Types (Minutes, Tallied (..), Tally)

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
  Double ->
  RVar (Tally Goal) ->
  RVar Minutes ->
  PlayerSummary ->
  RVar (PointsBreakdown (Tally Point))
predictPoints attackMult expConcede mins ps = do
  mins' <- mins
  let pbAppearance = minutesPoints mins'
  pbConceded <- predictConcededPoints expConcede mins' ps
  pbScored <- predictGoalPoints attackMult mins' ps
  pbAssists <- predictAssistPoints attackMult mins' ps
  pbDefCon <- predictDefConPoints mins' ps
  pbYellows <- predictSimple mins' yellowCardPoints psYellows ps
  pbReds <- predictSimple mins' redCardPoints psReds ps
  pbOwnGoals <- predictSimple mins' ownGoalPoints psOwnGoals ps
  pbPenMiss <- predictSimple mins' penMissPoints psPenMiss ps
  pbSaves <- predictSavePoints mins' ps
  pbPenSaves <- predictSimple mins' penSavePoints psPenSave ps
  pure PointsBreakdown {..}

predictConcededPoints ::
  RVar (Tally Goal) ->
  Minutes ->
  PlayerSummary ->
  RVar (Tally Point)
predictConcededPoints conceded mins PlayerSummary {psPos} = do
  totalConceded <- conceded <&> fromIntegral
  binomial totalConceded (realToFrac mins / 90 :: Double)
    <&> (fromInteger >>> goalsConcPoints psPos mins)

predictGoalPoints ::
  Double ->
  Minutes ->
  PlayerSummary ->
  RVar (Tally Point)
predictGoalPoints attackMult mins ps
  | psMins ps < 1 = pure 0
  | otherwise =
      goalsPerMin * realToFrac mins
        & poisson
        <&> (fromInteger >>> goalPoints (psPos ps))
  where
    goalsPerMin =
      attackMult
        * realToFrac (psScored ps)
        / realToFrac (psMins ps)

predictAssistPoints ::
  Double ->
  Minutes ->
  PlayerSummary ->
  RVar (Tally Point)
predictAssistPoints attackMult mins ps
  | psMins ps < 1 = pure 0
  | otherwise = do
      assistsPerMin * realToFrac mins
        & poisson
        <&> (fromInteger >>> assistPoints)
  where
    assistsPerMin =
      attackMult
        * realToFrac (psAssists ps)
        / realToFrac (psMins ps)

predictDefConPoints :: Minutes -> PlayerSummary -> RVar (Tally Point)
predictDefConPoints mins ps
  | psMins ps < 1 = pure 0
  | otherwise = do
      defCons <- defConsPerMin * realToFrac mins & poisson <&> fromInteger
      pure $ case defConRequired (psPos ps) of
        Just r | defCons >= r -> defConPoints
        _ -> 0
  where
    defConsPerMin :: Double =
      realToFrac (psDefCons ps)
        / realToFrac (psMins ps)

predictSimple ::
  Minutes ->
  Tally Point ->
  (PlayerSummary -> Tally a) ->
  PlayerSummary ->
  RVar (Tally Point)
predictSimple mins points f ps
  | psMins ps < 1 = pure 0
  | otherwise =
      hitsPerMin * realToFrac mins
        & poisson
        <&> (fromInteger >>> (* points))
  where
    hitsPerMin :: Double = realToFrac (f ps) / realToFrac (psMins ps)

predictSavePoints :: Minutes -> PlayerSummary -> RVar (Tally Point)
predictSavePoints mins ps
  | psMins ps < 1 = pure 0
  | otherwise =
      savesPerMin * realToFrac mins
        & poisson
        <&> (fromInteger >>> (`div` 3) >>> (* threeShotsSavedPoints))
  where
    savesPerMin :: Double = realToFrac (psSaved ps) / realToFrac (psMins ps)
