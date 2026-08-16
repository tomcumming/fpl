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
import Data.Time (Year)
import Fpl.Types (Fixture (..), GameWeek (..), Goals (..), Result (..), Team)
import System.Directory (listDirectory)
import System.FilePath (takeBaseName, (</>))
import Text.Read (readEither)

loadAllFixtures ::
  M.Map T.Text Team ->
  FilePath ->
  IO (Sq.Seq (Fixture, Maybe Result))
loadAllFixtures teams dir =
  listDirectory dir
    >>= (traverse loadYear >=> (fold >>> pure))
  where
    loadYear path = do
      year <-
        takeBaseName path
          & (readEither >>> either (fileNameError path >>> fail) pure)
      loadFixturesFile teams year (dir </> path)

    fileNameError fn msg =
      "Failed to read year from filename: "
        <> show fn
        <> " - "
        <> msg

loadFixturesFile ::
  M.Map T.Text Team ->
  Year ->
  FilePath ->
  IO (Sq.Seq (Fixture, Maybe Result))
loadFixturesFile teams year path = do
  Aeson.eitherDecodeFileStrict path
    >>= ( (>>= Aeson.parseEither (parseFixturesFile teams year))
            >>> either fail pure
        )

parseFixturesFile ::
  M.Map T.Text Team ->
  Year ->
  Aeson.Value ->
  Aeson.Parser (Sq.Seq (Fixture, Maybe Result))
parseFixturesFile teams year =
  Aeson.withArray "GameWeeks" $
    traverse (parseGameWeek teams year) <&> (<&> fold)

parseGameWeek :: M.Map T.Text Team -> Year -> Aeson.Value -> Aeson.Parser (Sq.Seq (Fixture, Maybe Result))
parseGameWeek teams fixtYear =
  Aeson.withArray "GameWeek" $
    toList >>> \case
      Aeson.Object gwo : vs -> do
        gw <- gwo Aeson..: "matchWeek" <&> GameWeek
        traverse (parseFixture teams) vs
          <&> (fmap (go gw) >>> Sq.fromList)
      _ -> fail "Expected an object head"
  where
    go :: GameWeek -> (Team, Team, Maybe Result) -> (Fixture, Maybe Result)
    go fixtGw (fixtHome, fixtAway, mr) = (Fixture {..}, mr)

parseFixture :: M.Map T.Text Team -> Aeson.Value -> Aeson.Parser (Team, Team, Maybe Result)
parseFixture teams = Aeson.withArray "FixtureResult" $ \v -> do
  ((homeVal, awayVal), mres) <- case toList v of
    [homeVal, awayVal] -> pure ((homeVal, awayVal), Nothing)
    [homeVal, homeScoreVal, awayScoreVal, awayVal] -> do
      homeScore <- Aeson.parseJSON homeScoreVal <&> Goals
      awayScore <- Aeson.parseJSON awayScoreVal <&> Goals
      pure ((homeVal, awayVal), Just (Result homeScore awayScore))
    _ -> fail "Expected 2 or 4 items"

  home <- parseTeamName teams homeVal
  away <- parseTeamName teams awayVal

  pure (home, away, mres)

parseTeamName :: M.Map T.Text Team -> Aeson.Value -> Aeson.Parser Team
parseTeamName teams teamName =
  Aeson.parseJSON teamName
    >>= ( (teams M.!?)
            >>> maybe ("Unknown team " <> show teamName & fail) pure
        )
