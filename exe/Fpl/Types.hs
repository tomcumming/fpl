module Fpl.Types where

import Data.Aeson qualified as Aeson
import Data.Time (Year)

-- | Season specified by year of first fixture
newtype Season = Season Year
  deriving newtype (Eq, Ord, Enum, Show, Read)

-- | Unique Team Code from FPL
newtype TeamCode = TeamCode Int
  deriving newtype (Eq, Ord, Enum, Show)

-- | Team Id from FPL, varies per season
newtype TeamId = TeamId Int
  deriving newtype (Eq, Ord, Enum, Show)

-- | Unique Player Code from FPL
newtype PlayerCode = PlayerCode Int
  deriving newtype (Eq, Ord, Enum, Show)

-- | Stupid ID for each player for each season
newtype PlayerId = PlayerId Int
  deriving newtype (Eq, Ord, Enum, Show)

data Fixture = Fixture
  { fixtSeason :: Season,
    fixtGw :: GameWeek,
    fixtHome :: TeamCode,
    fixtAway :: TeamCode
  }
  deriving (Eq, Ord, Show)

data Result = Result
  { resHome :: Tally Goal,
    resAway :: Tally Goal
  }
  deriving (Eq, Ord, Show)

data Tallied
  = Point
  | Goal
  | Assist
  | PenSave
  | PenMiss
  | DefCon
  | ShotSave
  | YellowCard
  | RedCard
  | OwnGoal
  | BonusPoint

newtype GameWeek = GameWeek Int
  deriving newtype (Eq, Ord, Enum, Show)

newtype Minutes = Minutes Double
  deriving newtype (Eq, Ord, Num, Real, Fractional, RealFrac, Show)

newtype Tally (a :: Tallied) = Tally Int
  deriving newtype
    ( Eq,
      Ord,
      Enum,
      Num,
      Real,
      Integral,
      Show,
      Aeson.FromJSON,
      Aeson.ToJSON
    )

newtype Expected (a :: Tallied) = Expected {getExpected :: Double}
  deriving newtype
    ( Eq,
      Ord,
      Num,
      Real,
      Floating,
      Fractional,
      RealFrac,
      RealFloat,
      Show
    )

data Pos
  = GK
  | Def
  | Mid
  | Att
  deriving (Eq, Ord, Enum, Bounded, Show)

newtype Pounds = Pounds Double
  deriving newtype (Eq, Ord, Num, Real, Fractional, Show)
