module Fpl.Rules.Scoring
  ( minutesPoints,
    goalPoints,
    assistPoints,
    goalsConcPoints,
    defConRequired,
    defConPoints,
    penSavePoints,
    threeShotsSavedPoints,
    yellowCardPoints,
    redCardPoints,
    ownGoalPoints,
    penMissPoints,
  )
where

import Control.Category ((>>>))
import Fpl.Types (Minutes, Pos (..), Tallied (..), Tally)

minutesPoints :: Minutes -> Tally Point
minutesPoints mins
  | mins >= 60 = 2
  | mins > 0 = 1
  | otherwise = 0

goalPoints :: Pos -> Tally Goal -> Tally Point
goalPoints = \case
  GK -> go 10
  Def -> go 6
  Mid -> go 5
  Att -> go 4
  where
    go x = fromIntegral >>> (* x)

assistPoints :: Tally Assist -> Tally Point
assistPoints = fromIntegral >>> (* 3)

goalsConcPoints :: Pos -> Minutes -> Tally Goal -> Tally Point
goalsConcPoints = \case
  GK -> go
  Def -> go
  Mid -> \cases
    mins 0 | mins >= 60 -> 1
    _ _ -> 0
  Att -> \_ _ -> 0
  where
    go mins =
      fromIntegral >>> \case
        0 | mins >= 60 -> 4
        x -> (-1) * (x `div` 2)

defConRequired :: Pos -> Maybe (Tally DefCon)
defConRequired = \case
  GK -> Nothing
  Def -> Just 10
  Mid -> Just 12
  Att -> Just 12

defConPoints :: Tally Point
defConPoints = 2

penSavePoints :: Tally Point
penSavePoints = 5

threeShotsSavedPoints :: Tally Point
threeShotsSavedPoints = 1

yellowCardPoints :: Tally Point
yellowCardPoints = -1

redCardPoints :: Tally Point
redCardPoints = -3

ownGoalPoints :: Tally Point
ownGoalPoints = -2

penMissPoints :: Tally Point
penMissPoints = -2
