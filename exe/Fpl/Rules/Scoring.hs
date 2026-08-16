module Fpl.Rules.Scoring
  ( minutesPoints,
    goalPoints,
    assistPoints,
    goalsConcPoints,
  )
where

import Control.Category ((>>>))
import Fpl.Types (Assists, Goals, Minutes, Points, Pos (..))

minutesPoints :: Minutes -> Points
minutesPoints mins
  | mins >= 60 = 2
  | mins > 0 = 1
  | otherwise = 0

goalPoints :: Pos -> Goals -> Points
goalPoints = \case
  GK -> go 10
  Def -> go 6
  Mid -> go 5
  Att -> go 4
  where
    go x = fromIntegral >>> (* x)

assistPoints :: Assists -> Points
assistPoints = fromIntegral >>> (* 3)

goalsConcPoints :: Pos -> Goals -> Points
goalsConcPoints = \case
  GK -> go
  Def -> go
  Mid -> const 0
  Att -> const 0
  where
    go =
      fromIntegral >>> \case
        0 -> 4
        x -> (-1) * (x `div` 2)
