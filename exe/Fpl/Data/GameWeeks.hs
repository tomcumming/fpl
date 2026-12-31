module Fpl.Data.GameWeeks (GameWeekData (..), loadSeason) where

import Control.Category ((>>>))
import Control.Monad ((>=>))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Data.Text qualified as T
import Fpl.Types (GameWeek, Minutes, PlayerCode, PlayerId, Season)
import System.Directory (listDirectory)
import System.FilePath (takeBaseName, (</>))
import Text.Read (readMaybe)

data GameWeekData = GameWeekData
  { gwdPlayers :: M.Map PlayerCode [Minutes]
  }

loadSeason :: M.Map PlayerId PlayerCode -> FilePath -> Season -> IO (M.Map GameWeek GameWeekData)
loadSeason idMap root season = do
  fps <- listDirectory seasonPath <&> (fmap (seasonPath </>))
  traverse (loadFile idMap) fps <&> M.fromList
  where
    seasonPath = root </> show season

loadFile :: M.Map PlayerId PlayerCode -> FilePath -> IO (GameWeek, GameWeekData)
loadFile idMap path = do
  gw <-
    takeBaseName path & \case
      bn | Just season <- readMaybe bn -> toEnum season & pure
      _ -> "Cant parse season from: " <> show path & fail
  Aeson.eitherDecodeFileStrict path
    >>= ( (>>= Aeson.parseEither (parseGameWeekData idMap))
            >>> either ((("Cant load " <> show path) <>) >>> fail) pure
        )
    >>= ((gw,) >>> pure)

parseGameWeekData :: M.Map PlayerId PlayerCode -> Aeson.Value -> Aeson.Parser GameWeekData
parseGameWeekData idMap =
  Aeson.parseJSON
    >=> (Aeson..: "elements")
    >=> traverse (parsePlayer idMap)
    >=> (M.fromList >>> GameWeekData >>> pure)

parsePlayer :: M.Map PlayerId PlayerCode -> Aeson.Object -> Aeson.Parser (PlayerCode, [Minutes])
parsePlayer idMap o = do
  pid <- o Aeson..: "id" <&> toEnum
  pcode <-
    idMap M.!? pid & \case
      Nothing -> "Could not locate player " <> show pid & fail
      Just pc -> pure pc
  expls <- o Aeson..: "explain"
  stats <- traverse (Aeson..: "stats") expls <&> concat @[]
  mins <- traverse tryParseMins stats <&> catMaybes
  pure (pcode, mins)

tryParseMins :: Aeson.Object -> Aeson.Parser (Maybe Minutes)
tryParseMins o =
  o Aeson..: "identifier" >>= \case
    ("minutes" :: T.Text) -> o Aeson..: "value" <&> (realToFrac @Double >>> Just)
    _ -> pure Nothing
