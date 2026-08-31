module Fpl.Data.Fixtures
  ( loadAllFixtures,
    loadFixturesFile,
  )
where

import Control.Category ((>>>))
import Control.Monad ((>=>))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Foldable (fold, toList)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Map qualified as M
import Data.Sequence qualified as Sq
import Data.Text qualified as T
import Fpl.Types
  ( Fixture (..),
    GameWeek (..),
    Result (..),
    Season,
    TeamCode,
  )
import System.Directory (listDirectory)
import System.FilePath (takeBaseName, (</>))
import Text.Read (readEither)

loadAllFixtures ::
  M.Map T.Text TeamCode ->
  FilePath ->
  IO (Sq.Seq (Fixture, Maybe Result))
loadAllFixtures teams dir =
  listDirectory dir
    >>= (traverse loadYear >=> (fold >>> pure))
  where
    loadYear path = do
      season <-
        takeBaseName path
          & (readEither >>> either (fileNameError path >>> fail) pure)
      loadFixturesFile teams season (dir </> path)

    fileNameError fn msg =
      "Failed to read year from filename: "
        <> show fn
        <> " - "
        <> msg

loadFixturesFile ::
  M.Map T.Text TeamCode ->
  Season ->
  FilePath ->
  IO (Sq.Seq (Fixture, Maybe Result))
loadFixturesFile teams season path = do
  Aeson.eitherDecodeFileStrict path
    >>= ( (>>= Aeson.parseEither (parseFixturesFile teams season))
            >>> either fail pure
        )

parseFixturesFile ::
  M.Map T.Text TeamCode ->
  Season ->
  Aeson.Value ->
  Aeson.Parser (Sq.Seq (Fixture, Maybe Result))
parseFixturesFile teams season =
  Aeson.withArray "GameWeeks" $
    traverse (parseGameWeek teams season) <&> (<&> fold)

parseGameWeek :: M.Map T.Text TeamCode -> Season -> Aeson.Value -> Aeson.Parser (Sq.Seq (Fixture, Maybe Result))
parseGameWeek teams fixtSeason =
  Aeson.withArray "GameWeek" $
    toList >>> \case
      Aeson.Object gwo : vs -> do
        gw <- gwo Aeson..: "matchWeek" <&> GameWeek
        traverse (parseFixture teams) vs
          <&> (fmap (go gw) >>> Sq.fromList)
      _ -> fail "Expected an object head"
  where
    go :: GameWeek -> (TeamCode, TeamCode, Maybe Result) -> (Fixture, Maybe Result)
    go fixtGw (fixtHome, fixtAway, mr) = (Fixture {..}, mr)

parseFixture :: M.Map T.Text TeamCode -> Aeson.Value -> Aeson.Parser (TeamCode, TeamCode, Maybe Result)
parseFixture teams = Aeson.withArray "FixtureResult" $ \v -> do
  ((homeVal, awayVal), mres) <- case toList v of
    [homeVal, awayVal] -> pure ((homeVal, awayVal), Nothing)
    [homeVal, homeScoreVal, awayScoreVal, awayVal] -> do
      homeScore <- Aeson.parseJSON homeScoreVal
      awayScore <- Aeson.parseJSON awayScoreVal
      pure ((homeVal, awayVal), Just (Result homeScore awayScore))
    _ -> fail "Expected 2 or 4 items"

  home <- parseTeamName teams homeVal
  away <- parseTeamName teams awayVal

  pure (home, away, mres)

parseTeamName :: M.Map T.Text TeamCode -> Aeson.Value -> Aeson.Parser TeamCode
parseTeamName teams teamName =
  Aeson.parseJSON teamName
    >>= ( (teams M.!?)
            >>> maybe ("Unknown team " <> show teamName & fail) pure
        )
