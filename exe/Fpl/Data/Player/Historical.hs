module Fpl.Data.Player.Historical
  ( PlayerSeason (..),
    PlayerMatchStats (..),
    loadPlayerHistorical,
  )
where

import Control.Category ((>>>))
import Control.Monad ((>=>))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Data.Vector.Strict qualified as V
import Fpl.Types (GameWeek, Minutes, PlayerCode, Season, Tallied (..), Tally, TeamId)
import System.Directory (listDirectory)
import System.FilePath qualified as FilePath
import Text.Read (readMaybe)

newtype PlayerSeason team = PlayerSeason
  { psPlayed :: V.Vector (PlayerMatchStats team)
  }
  deriving (Functor, Foldable, Traversable)
  deriving newtype (Show)

data PlayerMatchStats team = PlayerMatchStats
  { pmsGameWeek :: GameWeek,
    pmsOpponent :: team,
    pmsWasHome :: Bool,
    pmsTeamScored :: Tally Goal,
    pmsTeamConceded :: Tally Goal,
    pmsMins :: Minutes,
    pmsScored :: Tally Goal,
    pmsAssists :: Tally Assist,
    pmsBPS :: Tally BonusPoint,
    pmsPenSave :: Tally PenSave,
    pmsPenMiss :: Tally PenMiss,
    pmsDefCons :: Tally DefCon,
    pmsShotsSaved :: Tally ShotSave,
    pmsYellows :: Tally YellowCard,
    pmsReds :: Tally RedCard,
    pmsOwnGoals :: Tally OwnGoal
  }
  deriving (Show, Functor, Foldable, Traversable)

loadPlayerHistorical ::
  FilePath ->
  IO (M.Map PlayerCode (M.Map Season (PlayerSeason TeamId)))
loadPlayerHistorical basePath = do
  seasonPaths <- listDirectory basePath <&> fmap (basePath FilePath.</>)
  seasonData <- traverse loadSeason seasonPaths
  seasonData
    & fmap (\(season, pss) -> pss <&> M.singleton season)
    & M.unionsWith (<>)
    & pure

loadSeason :: FilePath -> IO (Season, M.Map PlayerCode (PlayerSeason TeamId))
loadSeason path = do
  season <-
    FilePath.takeBaseName path
      & readMaybe
      & maybe ("Cant parse season name: " <> show path & fail) pure
  pss <-
    listDirectory path
      >>= (fmap (path FilePath.</>) >>> pure)
      >>= traverse loadPlayerSeason
      >>= (catMaybes >>> M.fromList >>> pure)
  pure (season, pss)

loadPlayerSeason ::
  FilePath ->
  IO (Maybe (PlayerCode, PlayerSeason TeamId))
loadPlayerSeason path =
  Aeson.decodeFileStrict path
    >>= maybe ("Could parse JSON " <> show path & fail) pure
    >>= ( Aeson.parseEither parseRoot
            >>> either
              ((("Parsing: " <> show path <> " : ") <>) >>> fail)
              pure
        )
  where
    parseRoot ::
      Aeson.Object ->
      Aeson.Parser (Maybe (PlayerCode, PlayerSeason TeamId))
    parseRoot root = do
      psPlayed <-
        root Aeson..: "history"
          >>= traverse parseMatchStats
          >>= (V.fromList >>> pure)
      pcs <-
        root Aeson..: "history_past"
          >>= traverse parseHistorical
          >>= (V.fromList >>> pure)
      if V.null psPlayed && V.null pcs
        then pure Nothing
        else do
          pc <- pcs V.!? 0 & maybe ("No historical_past: " <> show path & fail) pure
          Just (pc, PlayerSeason {..}) & pure

    parseMatchStats ::
      Aeson.Object ->
      Aeson.Parser (PlayerMatchStats TeamId)
    parseMatchStats ms = do
      pmsGameWeek <- ms Aeson..: "round" >>= (toEnum >>> pure)
      pmsOpponent <- ms Aeson..: "opponent_team" >>= (toEnum >>> pure)
      pmsWasHome <- ms Aeson..: "was_home"
      hTeamScore <- ms Aeson..: "team_h_score"
      aTeamScore <- ms Aeson..: "team_a_score"
      let pmsTeamScored = if pmsWasHome then hTeamScore else aTeamScore
      let pmsTeamConceded = if pmsWasHome then aTeamScore else hTeamScore
      pmsMins <- ms Aeson..: "minutes" >>= (realToFrac @Int >>> pure)
      pmsScored <- ms Aeson..: "goals_scored"
      pmsAssists <- ms Aeson..: "assists"
      pmsBPS <- ms Aeson..: "bps"
      pmsPenSave <- ms Aeson..: "penalties_saved"
      pmsPenMiss <- ms Aeson..: "penalties_missed"
      pmsDefCons <- ms Aeson..: "defensive_contribution"
      pmsShotsSaved <- ms Aeson..: "saves"
      pmsYellows <- ms Aeson..: "yellow_cards"
      pmsReds <- ms Aeson..: "red_cards"
      pmsOwnGoals <- ms Aeson..: "own_goals"
      pure PlayerMatchStats {..}

    parseHistorical :: Aeson.Object -> Aeson.Parser PlayerCode
    parseHistorical = (Aeson..: "element_code") >=> (toEnum >>> pure)
