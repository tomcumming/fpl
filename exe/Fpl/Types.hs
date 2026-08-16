module Fpl.Types where

import Control.Category ((>>>))
import Data.Text qualified as T
import Data.Time (Year)

-- | This is a team short-name
newtype Team = Team {teamShortName :: T.Text}
  deriving newtype (Eq, Ord)

instance Show Team where show = teamShortName >>> T.unpack

data Fixture = Fixture
  { -- | Year the season started
    fixtYear :: Year,
    fixtGw :: GameWeek,
    fixtHome :: Team,
    fixtAway :: Team
  }
  deriving (Eq, Ord, Show)

data Result = Result
  { resHome :: Goals,
    resAway :: Goals
  }
  deriving (Eq, Ord, Show)

newtype GameWeek = GameWeek Int
  deriving newtype (Eq, Ord, Enum, Show)

newtype Minutes = Minutes Double
  deriving newtype (Eq, Ord, Num, Real, Fractional, Show)

newtype Points = Points Int
  deriving newtype (Eq, Ord, Enum, Num, Integral, Real, Show)

newtype Goals = Goals Int
  deriving newtype (Eq, Ord, Enum, Num, Integral, Real, Show)

newtype Assists = Assists Int
  deriving newtype (Eq, Ord, Enum, Num, Integral, Real, Show)

data Pos
  = GK
  | Def
  | Mid
  | Att
  deriving (Eq, Ord, Enum, Bounded, Show)
