module Fpl.Data.Bootstrap
  ( SeasonData (..),
    PlayerSummary (..),
    loadBootstrapData,
  )
where

import Control.Category ((>>>))
import Control.Monad ((>=>))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Foldable (fold)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Vector.Strict qualified as V
import Fpl.Types
  ( Minutes,
    PlayerCode,
    PlayerId,
    Pos (..),
    Pounds,
    Season,
    Tallied (..),
    Tally,
    TeamCode,
    TeamId,
  )
import System.Directory (listDirectory)
import System.FilePath (takeBaseName)
import System.FilePath qualified as FilePath
import Text.Read (readMaybe)

data SeasonData = SeasonData
  { sdTeamIds :: M.Map TeamCode TeamId,
    sdTeamShorts :: M.Map TeamCode T.Text,
    sdPlayers :: M.Map PlayerCode PlayerSummary,
    sdPlayerIds :: M.Map PlayerId PlayerCode
  }

data PlayerSummary = PlayerSummary
  { psId :: PlayerId,
    psName :: T.Text,
    psTeam :: TeamCode,
    psPos :: Pos,
    psCost :: Pounds,
    psMins :: Minutes,
    psScored :: Tally Goal,
    psAssists :: Tally Assist,
    psBPS :: Tally BonusPoint,
    psDefCons :: Tally DefCon,
    psPenMiss :: Tally PenMiss,
    psOwnGoals :: Tally OwnGoal,
    psYellows :: Tally YellowCard,
    psReds :: Tally RedCard,
    psSaved :: Tally ShotSave,
    psPenSave :: Tally PenSave
  }
  deriving (Show)

loadBootstrapData :: FilePath -> IO (M.Map Season SeasonData)
loadBootstrapData basePath =
  listDirectory basePath
    >>= (fmap (basePath FilePath.</>) >>> traverse loadSeason)
    >>= (M.fromList >>> pure)

loadSeason :: FilePath -> IO (Season, SeasonData)
loadSeason path = do
  season <-
    takeBaseName path
      & readMaybe
      & maybe ("Could not parse year from " <> show path & fail) pure
  Aeson.decodeFileStrict path
    >>= maybe ("Could parse JSON " <> show path & fail) pure
    >>= ( Aeson.parseEither parseBootstrapFile
            >>> either
              ((("Parsing: " <> show path <> " : ") <>) >>> fail)
              ((season,) >>> pure)
        )

parseBootstrapFile :: Aeson.Object -> Aeson.Parser SeasonData
parseBootstrapFile root = do
  teamObs :: V.Vector Aeson.Object <- root Aeson..: "teams" <&> V.fromList
  teamCodes <- traverse ((Aeson..: "code") >=> (toEnum >>> pure)) teamObs
  teamIds <- traverse ((Aeson..: "id") >=> (toEnum >>> pure)) teamObs
  teamShorts <- traverse (Aeson..: "short_name") teamObs
  sdPlayers <-
    root Aeson..: "elements"
      >>= traverse parsePlayerSummary
      >>= (M.fromList >>> pure)
  pure
    SeasonData
      { sdTeamIds = V.zipWith M.singleton teamCodes teamIds & fold,
        sdTeamShorts = V.zipWith M.singleton teamCodes teamShorts & fold,
        sdPlayers,
        sdPlayerIds =
          M.toAscList sdPlayers
            <&> (\(pc, ps) -> (psId ps, pc))
            & M.fromList
      }

parsePlayerSummary :: Aeson.Object -> Aeson.Parser (PlayerCode, PlayerSummary)
parsePlayerSummary root = do
  pc <- root Aeson..: "code" <&> toEnum
  psId <- root Aeson..: "id" <&> toEnum
  psName <- root Aeson..: "web_name"
  psTeam <- root Aeson..: "team_code" <&> toEnum
  psPos <- root Aeson..: "element_type" >>= parsePosition
  psCost <- root Aeson..: "now_cost" <&> parsePounds
  psMins <- root Aeson..: "minutes" <&> fromInteger
  psScored <- root Aeson..: "goals_scored"
  psAssists <- root Aeson..: "assists"
  psBPS <- root Aeson..: "bps"
  psDefCons <- root Aeson..: "defensive_contribution"
  psPenMiss <- root Aeson..: "penalties_missed"
  psOwnGoals <- root Aeson..: "own_goals"
  psYellows <- root Aeson..: "yellow_cards"
  psReds <- root Aeson..: "red_cards"
  psSaved <- root Aeson..: "saves"
  psPenSave <- root Aeson..: "penalties_saved"
  pure (pc, PlayerSummary {..})
  where
    parsePounds :: Int -> Pounds
    parsePounds = realToFrac >>> (/ 10)

    parsePosition :: Int -> Aeson.Parser Pos
    parsePosition = \case
      1 -> pure GK
      2 -> pure Def
      3 -> pure Mid
      4 -> pure Att
      n -> "Not a valid position: " <> show n & fail
