module Fpl.Data.PlayerStats
  ( PlayerStatsFile (..),
    Event (..),
  )
where

import Data.Aeson qualified as Aeson
import Data.Sequence qualified as Sq
import Data.Time (UTCTime)
import Fpl.Types (GameWeek)

data PlayerStatsFile = PlayerStatsFile
  {psfEvents :: Sq.Seq Event}
  deriving (Show)

data Event = Event
  { evGameWeek :: GameWeek,
    evDeadline :: UTCTime,
    evFinished :: Bool
  }
  deriving (Show)

instance Aeson.FromJSON PlayerStatsFile where
  parseJSON = Aeson.withObject "PlayerStats" $ \o -> do
    eventsVals <- o Aeson..: "events"
    psfEvents <- traverse Aeson.parseJSON eventsVals
    pure PlayerStatsFile {..}

instance Aeson.FromJSON Event where
  parseJSON = Aeson.withObject "Event" $ \o -> do
    evGameWeek <- toEnum <$> o Aeson..: "id"
    evDeadline <- o Aeson..: "deadline_time"
    evFinished <- o Aeson..: "finished"
    pure Event {..}
